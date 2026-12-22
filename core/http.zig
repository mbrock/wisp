//! Native HTTP/1.1 driver. Each connection worker also performs its own
//! file reads, so a full set of parked requests cannot starve the I/O pool.
const std = @import("std");
const Io = std.Io;
const Stream = Io.net.Stream;
const posix = std.posix;
const Host = @import("host.zig");
const Allocator = std.mem.Allocator;
const request_ms = 5000;
const idle_ms = 10000;

fn now(io: Io) i64 {
    return Io.Clock.awake.now(io).toMilliseconds();
}

var stopping = std.atomic.Value(bool).init(false);
fn stop(_: posix.SIG) callconv(.c) void {
    stopping.store(true, .release);
}

const Exchange = struct {
    event: Host.Event,
    arena: Allocator,
    command: Host.Command = undefined,
    ready: Io.Event = .unset,
};

const Driver = struct {
    io: Io,
    gpa: Allocator,
    files: []const Io.File,
    clock: *std.atomic.Value(i64),
    inbox: Io.Queue(*Exchange),
    sockets: Io.Queue(Stream),
    mutex: Io.Mutex = .init,
    active: [Host.capacity]?Stream = @splat(null),
    deadlines: [Host.capacity]i64 = @splat(0),

    // A worker cannot return or free its arena until the owner acknowledges
    // its event. One message per worker bounds the queue even during shutdown.
    fn exchange(d: *Driver, arena: Allocator, event: Host.Event) Host.Command {
        var ex = Exchange{ .event = event, .arena = arena };
        d.inbox.putOneUncancelable(d.io, &ex) catch unreachable;
        ex.ready.waitUncancelable(d.io);
        return ex.command;
    }

    fn evaluate(d: *Driver, host: *Host) void {
        while (d.inbox.getOneUncancelable(d.io)) |ex| {
            defer ex.ready.set(d.io);
            if (stopping.load(.acquire)) {
                switch (ex.event) {
                    .admit => {
                        ex.command = .drop;
                        continue;
                    },
                    .complete => |*c| c.outcome = .disconnect,
                }
            }
            ex.command = host.turn(ex.arena, now(d.io), ex.event) catch |err|
                .{ .reply = .failed(@errorName(err)) };
        } else |_| {}
    }

    fn watch(d: *Driver, time: i64) void {
        d.clock.store(time, .monotonic);
        d.mutex.lockUncancelable(d.io);
        defer d.mutex.unlock(d.io);
        for (d.active, d.deadlines) |maybe, deadline| {
            if (maybe) |stream| {
                if (time >= deadline) stream.shutdown(d.io, .both) catch {};
            }
        }
    }

    fn worker(d: *Driver, slot: usize) Io.Cancelable!void {
        while (d.sockets.getOneUncancelable(d.io)) |stream| {
            defer stream.close(d.io);
            d.mutex.lockUncancelable(d.io);
            d.active[slot] = stream;
            d.deadlines[slot] = now(d.io) + idle_ms;
            d.mutex.unlock(d.io);
            defer {
                d.mutex.lockUncancelable(d.io);
                d.active[slot] = null;
                d.mutex.unlock(d.io);
            }
            if (stopping.load(.acquire)) return;
            d.connection(stream, slot) catch |err| switch (err) {
                error.ReadFailed, error.WriteFailed, error.HttpConnectionClosing, error.HttpRequestTruncated => {},
                else => std.log.debug("HTTP: {s}", .{@errorName(err)}),
            };
        } else |_| {}
    }

    fn connection(d: *Driver, stream: Stream, slot: usize) !void {
        var in: [Host.max_head]u8 = undefined;
        var out: [4096]u8 = undefined;
        var reader = stream.reader(d.io, &in);
        var writer = stream.writer(d.io, &out);
        var server = std.http.Server.init(&reader.interface, &writer.interface);
        while (!stopping.load(.acquire)) {
            d.mutex.lockUncancelable(d.io);
            d.deadlines[slot] = now(d.io) + idle_ms;
            d.mutex.unlock(d.io);
            var req = server.receiveHead() catch |err| switch (err) {
                error.HttpHeadersInvalid => return reject(server.out, .bad_request),
                error.HttpHeadersOversize => return reject(server.out, .request_header_fields_too_large),
                else => return err,
            };
            const deadline = now(d.io) + request_ms;
            d.mutex.lockUncancelable(d.io);
            d.deadlines[slot] = deadline + 1000;
            d.mutex.unlock(d.io);
            var arena = std.heap.ArenaAllocator.init(d.gpa);
            defer arena.deinit();
            const a = arena.allocator();
            const request = receive(&req, a, deadline) catch |err| return reject(server.out, switch (err) {
                error.StreamTooLong => .payload_too_large,
                error.HttpExpectationFailed => .expectation_failed,
                error.TooManyHeaders => .request_header_fields_too_large,
                error.OutOfMemory => .service_unavailable,
                else => .bad_request,
            });
            var command = d.exchange(a, .{ .admit = .{ .slot = slot, .request = request } });
            while (command == .wait) {
                const wait = command.wait;
                var scratch = std.heap.ArenaAllocator.init(d.gpa);
                defer scratch.deinit();
                const outcome = d.perform(stream, wait.op, deadline, scratch.allocator());
                command = d.exchange(a, .{ .complete = .{ .ticket = wait.ticket, .outcome = outcome } });
            }
            if (command == .reply) if (command.reply.failure) |failure| {
                // Error text can hold request bytes. Keep each entry on one line.
                std.log.warn("{s} {s}: {f}", .{ request.method, request.path, std.ascii.hexEscape(failure, .lower) });
            };
            if (command == .drop or stopping.load(.acquire)) return;
            if (now(d.io) >= deadline) return reject(server.out, .gateway_timeout);
            const reply = command.reply;
            // std.http emits Connection: close with .none, even if a POST
            // reader has already put the connection back in the ready state.
            const unframed = reply.status == .no_content or reply.status == .not_modified;
            try req.respond(reply.body, .{
                .status = reply.status,
                .version = req.head.version,
                .extra_headers = reply.headers,
                .transfer_encoding = if (unframed) .none else null,
            });
            if (unframed or !req.head.keep_alive or server.reader.state != .ready) return;
        }
    }

    fn perform(d: *Driver, stream: Stream, op: Host.Operation, deadline: i64, scratch: Allocator) Host.Outcome {
        if (stopping.load(.acquire)) return .disconnect;
        switch (op) {
            .reject => |reason| return .{ .failed = reason },
            .read => |i| {
                // The previous Lisp turn may itself have used up the deadline.
                // The owner handles expiry before delivering any outcome.
                if (now(d.io) >= deadline) return .{ .failed = .io };
                const file = d.files[i];
                const len = file.length(d.io) catch return .{ .failed = .io };
                if (len > Host.max_response) return .{ .failed = .too_large };
                const buf = scratch.alloc(u8, @intCast(len)) catch return .{ .failed = .io };
                const n = file.readPositionalAll(d.io, buf, 0) catch return .{ .failed = .io };
                if (n != len) return .{ .failed = .io };
                return .{ .bytes = buf };
            },
            .wake_at => |wake| {
                // A reset/hangup can retire a pending timer without a write.
                var poll = [_]posix.pollfd{.{ .fd = stream.socket.handle, .events = 0, .revents = 0 }};
                while (!stopping.load(.acquire)) {
                    const remaining = @min(wake, deadline) - now(d.io);
                    if (remaining <= 0) return .elapsed;
                    if ((posix.poll(&poll, @intCast(@min(remaining, 50))) catch return .disconnect) > 0) return .disconnect;
                }
                return .disconnect;
            },
        }
    }
};

fn reject(writer: *Io.Writer, status: std.http.Status) !void {
    try writer.print("HTTP/1.1 {d} {s}\r\nConnection: close\r\nContent-Length: 0\r\n\r\n", .{ @intFromEnum(status), status.phrase().? });
    try writer.flush();
}

fn receive(req: *std.http.Server.Request, a: Allocator, deadline: i64) !Host.Request {
    const head = req.head;
    if (!std.mem.startsWith(u8, head.target, "/") or head.method == .CONNECT) return error.BadTarget;
    for (head.target) |c| if (c <= ' ' or c >= 127 or c == '#' or c == '\\') return error.BadTarget;
    if (head.transfer_compression != .identity or (head.content_length != null and head.transfer_encoding != .none)) return error.BadFraming;
    const body = head.method.requestHasBody();
    if (!body and ((head.content_length orelse 0) != 0 or head.transfer_encoding != .none or head.expect != null)) return error.BadFraming;
    if ((head.content_length orelse 0) > Host.max_body) return error.StreamTooLong;

    // Starting a body reader invalidates *all* borrowed strings in the head.
    const target = try a.dupe(u8, head.target);
    var parts = std.mem.splitScalar(u8, target, '?');
    const path = parts.first();
    var headers: std.ArrayList(std.http.Header) = .empty;
    var has_host = false;
    var lines = std.mem.splitSequence(u8, req.head_buffer, "\r\n");
    _ = lines.first();
    while (lines.next()) |line| {
        if (line.len == 0) break;
        if (headers.items.len >= Host.max_headers) return error.TooManyHeaders;
        const colon = std.mem.findScalar(u8, line, ':') orelse return error.BadHeader;
        const name = line[0..colon];
        const value = std.mem.trim(u8, line[colon + 1 ..], " \t");
        if (!Host.validHeader(.{ .name = name, .value = value })) return error.BadHeader;
        if (std.ascii.eqlIgnoreCase(name, "host")) {
            if (has_host or value.len == 0) return error.BadHeader;
            has_host = true;
        } else if (std.ascii.eqlIgnoreCase(name, "content-length")) {
            for (value) |c| if (!std.ascii.isDigit(c)) return error.BadFraming;
        } else if (std.ascii.eqlIgnoreCase(name, "transfer-encoding")) {
            if (!std.ascii.eqlIgnoreCase(value, "chunked")) return error.BadFraming;
        } else if (std.ascii.eqlIgnoreCase(name, "connection")) {
            if (!std.ascii.eqlIgnoreCase(value, "keep-alive")) req.head.keep_alive = false;
        }
        try headers.append(a, .{ .name = try a.dupe(u8, name), .value = try a.dupe(u8, value) });
    }
    if (!has_host and head.version == .@"HTTP/1.1") return error.BadHeader;
    var bytes: []const u8 = "";
    if (body) {
        if (head.transfer_encoding == .none and head.content_length == null) req.head.content_length = 0;
        const r = try req.readerExpectContinue(&.{});
        bytes = try r.allocRemaining(a, .limited(Host.max_body + 1));
        if (bytes.len > Host.max_body) return error.StreamTooLong;
        if (req.server.reader.state != .ready) return error.BadFraming;
    }
    return .{ .method = @tagName(head.method), .path = path, .query = parts.rest(), .headers = headers.items, .body = bytes, .deadline = deadline };
}

fn check(err: posix.E) !void {
    return switch (err) {
        .SUCCESS => {},
        .ADDRINUSE => error.AddressInUse,
        .ACCES => error.AccessDenied,
        else => posix.unexpectedErrno(err),
    };
}

// A keep-alive client leaves the port in TIME_WAIT when we stop. Io.net can
// only allow a restart by also setting SO_REUSEPORT, which would let two
// servers share the port and split its connections.
fn listen(io: Io, port: u16) !Io.net.Server {
    const sys = posix.system;
    const rc = sys.socket(posix.AF.INET, posix.SOCK.STREAM, 0);
    try check(posix.errno(rc));
    var socket = Io.net.Socket{ .handle = @intCast(rc), .address = .{ .ip4 = .loopback(port) } };
    errdefer socket.close(io);
    try posix.setsockopt(socket.handle, posix.SOL.SOCKET, posix.SO.REUSEADDR, std.mem.asBytes(&@as(c_int, 1)));
    var addr = posix.sockaddr.in{ .port = std.mem.nativeToBig(u16, port), .addr = @bitCast([4]u8{ 127, 0, 0, 1 }) };
    var len: posix.socklen_t = @sizeOf(@TypeOf(addr));
    try check(posix.errno(sys.bind(socket.handle, @ptrCast(&addr), len)));
    try check(posix.errno(sys.listen(socket.handle, 128)));
    try check(posix.errno(sys.getsockname(socket.handle, @ptrCast(&addr), &len)));
    socket.address.ip4.port = std.mem.bigToNative(u16, addr.port);
    return .{ .socket = socket, .options = {} };
}

pub fn serve(gpa: Allocator, io: Io, port: u16, app: []const u8, assets: []const []const u8) !void {
    const names = try gpa.alloc([]const u8, assets.len);
    defer gpa.free(names);
    const files = try gpa.alloc(Io.File, assets.len);
    defer gpa.free(files);
    var opened: usize = 0;
    defer for (files[0..opened]) |file| file.close(io);
    for (assets, 0..) |arg, i| {
        var parts = std.mem.splitScalar(u8, arg, '=');
        names[i] = parts.first();
        if (names[i].len == 0) return error.BadAsset;
        for (names[0..i]) |prior| if (std.mem.eql(u8, prior, names[i])) return error.DuplicateAsset;
        const path = if (parts.index == null) arg else parts.rest();
        files[i] = try Io.Dir.cwd().openFile(io, path, .{});
        opened += 1;
        if ((try files[i].stat(io)).kind != .file) return error.NotRegularFile;
    }
    var host: Host = undefined;
    var epoch: u64 = undefined;
    io.random(std.mem.asBytes(&epoch));
    try host.init(gpa, io, epoch, names, app);
    defer host.heap.deinit();
    var listener = try listen(io, port);
    defer listener.deinit(io);
    var events: [Host.capacity]*Exchange = undefined;
    var d = Driver{ .io = io, .gpa = gpa, .files = files, .clock = &host.service.clock, .inbox = .init(&events), .sockets = .init(&.{}) };
    var owner = try io.concurrent(Driver.evaluate, .{ &d, &host });
    defer {
        d.inbox.close(io);
        owner.await(io);
    }
    const handler: posix.Sigaction = .{ .handler = .{ .handler = stop }, .mask = posix.sigemptyset(), .flags = 0 };
    stopping.store(false, .release);
    var int: posix.Sigaction = undefined;
    var term: posix.Sigaction = undefined;
    posix.sigaction(.INT, &handler, &int);
    defer posix.sigaction(.INT, &int, null);
    posix.sigaction(.TERM, &handler, &term);
    defer posix.sigaction(.TERM, &term, null);
    var workers: Io.Group = .init;
    defer {
        stopping.store(true, .release);
        d.sockets.close(io);
        d.watch(std.math.maxInt(i64));
        workers.await(io) catch {};
    }
    for (0..Host.capacity) |i| try workers.concurrent(io, Driver.worker, .{ &d, i });
    std.log.info("Wisp HTTP listening on {f}", .{listener.socket.address});
    var poll = [_]posix.pollfd{.{ .fd = listener.socket.handle, .events = posix.POLL.IN, .revents = 0 }};
    while (!stopping.load(.acquire)) {
        const ready = try posix.poll(&poll, 50);
        d.watch(now(io));
        if (ready == 0) continue;
        const stream = listener.accept(io) catch |err| switch (err) {
            error.ConnectionAborted => continue,
            else => return err,
        };
        if (try d.sockets.put(io, &.{stream}, 0) == 0) stream.close(io);
    }
}
