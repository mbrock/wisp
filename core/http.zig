//! One nonblocking socket loop, one heap owner, and a bounded file pool.
//! A connection, a suspended Wisp request and a queued reply have independent
//! lifetimes. Only the loop touches descriptors and connection state.
const std = @import("std");
const Io = std.Io;
const posix = std.posix;
const sys = posix.system;
const Host = @import("host.zig");
const Wire = @import("http-wire.zig");
const Allocator = std.mem.Allocator;
const max_connections = 1024;
const Poller = @import("http-poll.zig").Poller(max_connections + 2);
const max_uploads = 32 * 1024 * 1024;
const max_replies = 128 * 1024 * 1024;
const request_ms = 5000;
const idle_ms = 10000;

fn now(io: Io) i64 {
    return Io.Clock.awake.now(io).toMilliseconds();
}

var stopping = std.atomic.Value(bool).init(false);
fn stop(_: posix.SIG) callconv(.c) void {
    stopping.store(true, .release);
}

const Storage = struct {
    arena: std.heap.ArenaAllocator,
    upload: usize = 0,
    reply: usize = 0,

    fn release(s: *Storage, d: *Driver) void {
        s.arena.deinit();
        d.uploads -= s.upload;
        _ = d.replies.fetchSub(s.reply, .monotonic);
        s.* = .{ .arena = .init(d.gpa) };
    }
};

const Connection = struct {
    socket: Poller.Watch,
    state: enum { head, interim, body, running, sleeping, writing, closed } = .head,
    deadline: i64,
    input: Wire.Input = .{},
    head: Wire.Head = undefined,
    body: Wire.Body = undefined,
    storage: Storage,
    task: ?*Task = null,
    output: Wire.Output = undefined,
    // Host.snapshot limits application headers. Leave space for framing.
    headers: [Host.max_head + 256]u8 = undefined,

    fn cancel(c: *Connection, d: *Driver) void {
        const t = c.task orelse return;
        t.conn = null;
        t.cancelled.store(true, .release);
        c.task = null;
        if (c.state == .sleeping) d.complete(t, .disconnect);
    }

    fn close(c: *Connection, d: *Driver) void {
        c.cancel(d);
        c.storage.release(d);
        _ = sys.close(c.socket.fd);
        c.state = .closed;
    }

    fn reject(c: *Connection, status: std.http.Status, time: i64) void {
        c.head.keep = false;
        c.output = .response(&c.headers, .@"HTTP/1.1", false, false, .{ .status = status });
        c.state = .writing;
        c.deadline = time + 1000;
    }

    fn parse(c: *Connection, d: *Driver, time: i64) void {
        c.advance(d, time) catch |err| c.reject(switch (err) {
            error.StreamTooLong => .payload_too_large,
            error.HttpExpectationFailed => .expectation_failed,
            error.TooManyHeaders => .request_header_fields_too_large,
            error.OutOfMemory => .service_unavailable,
            else => .bad_request,
        }, time);
    }

    fn advance(c: *Connection, d: *Driver, time: i64) !void {
        if (c.state == .head) {
            const a = c.storage.arena.allocator();
            c.head = try c.input.head(a) orelse return;
            c.deadline = time + request_ms;
            c.head.request.deadline = c.deadline;
            const size = if (c.head.chunked) Host.max_body else c.head.length;
            if (size > max_uploads - d.uploads) return c.reject(.service_unavailable, time);
            c.body = try .init(a, c.head);
            c.storage.upload = size;
            d.uploads += size;
            if (c.head.expect) {
                c.state = .interim;
                c.output = .{ .head = "HTTP/1.1 100 Continue\r\n\r\n" };
                return;
            }
            c.state = .body;
        }
        c.head.request.body = try c.body.take(&c.input) orelse return;
        const slot = d.free.findFirstSet() orelse return c.reject(.service_unavailable, time);
        d.free.unset(slot);
        const t = &d.tasks[slot];
        t.* = .{
            .conn = c,
            .slot = slot,
            .storage = c.storage,
            .request = c.head.request,
            .event = .{ .admit = .{ .slot = slot, .request = c.head.request } },
        };
        c.storage = .{ .arena = .init(d.gpa) };
        c.task = t;
        c.state = .running;
        d.enqueue(t);
    }

    fn read(c: *Connection, d: *Driver, time: i64) void {
        const n = posix.read(c.socket.fd, c.input.bytes[c.input.used..]) catch |err| switch (err) {
            error.WouldBlock => return,
            else => return c.close(d),
        };
        if (n == 0) return c.close(d);
        c.input.used += n;
        c.parse(d, time);
    }

    fn write(c: *Connection, d: *Driver, time: i64) void {
        const out = &c.output;
        // Bound the work per ready socket. The response body stays in its
        // original arena even when the kernel accepts only part of a write.
        var vec = [_]posix.iovec_const{
            .{ .base = out.head.ptr, .len = out.head.len },
            .{ .base = out.body.ptr, .len = @min(out.body.len, 256 * 1024) },
        };
        const msg = posix.msghdr_const{
            .name = null,
            .namelen = 0,
            .iov = &vec,
            .iovlen = if (out.body.len == 0) 1 else 2,
            .control = null,
            .controllen = 0,
            .flags = 0,
        };
        const rc = sys.sendmsg(c.socket.fd, &msg, posix.MSG.NOSIGNAL);
        switch (posix.errno(rc)) {
            .SUCCESS => {},
            .AGAIN, .INTR => return,
            else => return c.close(d),
        }
        if (rc == 0) return c.close(d);
        const n: usize = @intCast(rc);
        out.body = out.body[n -| out.head.len..];
        out.head = out.head[@min(n, out.head.len)..];
        if (out.head.len + out.body.len != 0) return;
        if (c.state == .interim) {
            c.state = .body;
        } else {
            if (!c.head.keep) return c.close(d);
            c.storage.release(d);
            c.state = .head;
            c.deadline = time + idle_ms;
        }
        // A single read can contain the body or the next pipelined request.
        c.parse(d, time);
    }

    fn ready(c: *Connection, d: *Driver, events: i16, time: i64) void {
        if (events & (posix.POLL.ERR | posix.POLL.NVAL) != 0) return c.close(d);
        // macOS reports IN | HUP for a peer's shutdown(SHUT_WR), even
        // while request bytes are pending. Read through to EOF in that case.
        if (events & posix.POLL.HUP != 0 and events & posix.POLL.IN == 0) return c.close(d);
        if (time >= c.deadline) {
            switch (c.state) {
                .running, .sleeping, .body => {
                    c.cancel(d);
                    c.reject(.gateway_timeout, time);
                },
                else => c.close(d),
            }
            return;
        }
        switch (c.state) {
            .head, .body => if (events & posix.POLL.IN != 0) c.read(d, time),
            .writing, .interim => if (events & posix.POLL.OUT != 0) c.write(d, time),
            .sleeping => if (time >= c.task.?.command.wait.op.wake_at) {
                c.state = .running;
                d.complete(c.task.?, .elapsed);
            },
            .running => {},
            .closed => unreachable,
        }
    }
};

// Exactly one queue or thread owns the task at a time. Only the reactor
// touches conn, and cancellation never frees an in-flight task's storage.
const Task = struct {
    conn: ?*Connection,
    slot: usize,
    cancelled: std.atomic.Value(bool) = .init(false),
    storage: Storage,
    request: Host.Request,
    event: Host.Event,
    command: Host.Command = undefined,
    consumed: ?*Io.Event = null,
};

const Driver = struct {
    io: Io,
    gpa: Allocator,
    files: []const Io.File,
    clock: *std.atomic.Value(i64),
    queued: *std.atomic.Value(usize),
    tasks: []Task,
    free: std.StaticBitSet(Host.capacity) = .full,
    uploads: usize = 0,
    replies: std.atomic.Value(usize) = .init(0),
    inbox: Io.Queue(*Task),
    reads: Io.Queue(*Task),
    done: Io.Queue(*Task),
    pipe: [2]posix.fd_t,

    fn enqueue(d: *Driver, t: *Task) void {
        _ = d.queued.fetchAdd(1, .monotonic);
        d.inbox.putOneUncancelable(d.io, t) catch unreachable;
    }

    fn complete(d: *Driver, t: *Task, outcome: Host.Outcome) void {
        t.event = .{ .complete = .{ .ticket = t.command.wait.ticket, .outcome = outcome } };
        d.enqueue(t);
    }

    fn evaluate(d: *Driver, host: *Host) void {
        while (d.inbox.getOneUncancelable(d.io)) |t| {
            _ = d.queued.fetchSub(1, .monotonic);
            t.command = d.turn(host, t);
            if (t.consumed) |event| {
                t.consumed = null;
                event.set(d.io);
            }
            switch (t.command) {
                .wait => |wait| switch (wait.op) {
                    .yield => {
                        // Rejoin the same FIFO as admissions and I/O completions.
                        d.complete(t, .ready);
                        continue;
                    },
                    .read => {
                        d.reads.putOneUncancelable(d.io, t) catch unreachable;
                        continue;
                    },
                    .reject => |reason| {
                        d.complete(t, .{ .failed = reason });
                        continue;
                    },
                    .wake_at => {},
                },
                .reply => |reply| {
                    if (reply.failure) |why| std.log.warn("{s} {s}: {f}", .{ t.request.method, t.request.path, std.ascii.hexEscape(why, .lower) });
                    // Only this thread adds bytes. At most one new snapshot
                    // exists outside the queued reply budget at a time.
                    if (reply.body.len > max_replies - d.replies.load(.monotonic)) {
                        _ = t.storage.arena.reset(.free_all);
                        t.command = .{ .reply = .{ .status = .service_unavailable } };
                    } else {
                        t.storage.reply = reply.body.len;
                        _ = d.replies.fetchAdd(reply.body.len, .monotonic);
                    }
                },
                .drop => {},
            }
            d.done.putOneUncancelable(d.io, t) catch unreachable;
            // The queue carries the data. A full nonblocking pipe already
            // guarantees a wakeup, including when completions coalesce.
            while (posix.errno(sys.write(d.pipe[1], "!", 1)) == .INTR) {}
        } else |_| {}
    }

    fn turn(d: *Driver, host: *Host, t: *Task) Host.Command {
        if (stopping.load(.acquire) or t.cancelled.load(.acquire)) switch (t.event) {
            .admit => return .drop,
            .complete => |*c| c.outcome = .disconnect,
        };
        return host.turn(t.storage.arena.allocator(), now(d.io), t.event) catch |err|
            .{ .reply = .failed(@errorName(err)) };
    }

    fn worker(d: *Driver) Io.Cancelable!void {
        while (d.reads.getOneUncancelable(d.io)) |t| {
            var scratch = std.heap.ArenaAllocator.init(d.gpa);
            defer scratch.deinit();
            var consumed: Io.Event = .unset;
            t.consumed = &consumed;
            d.complete(t, d.readFile(t, scratch.allocator()));
            // Bound outstanding file bytes to one result per worker. The
            // owner never waits on a worker, even when all four are busy.
            consumed.waitUncancelable(d.io);
        } else |_| {}
    }

    fn readFile(d: *Driver, t: *Task, a: Allocator) Host.Outcome {
        if (t.cancelled.load(.acquire) or stopping.load(.acquire)) return .disconnect;
        if (now(d.io) >= t.request.deadline) return .{ .failed = .io };
        const file = d.files[t.command.wait.op.read];
        const len = file.length(d.io) catch return .{ .failed = .io };
        if (len > Host.max_response) return .{ .failed = .too_large };
        const buf = a.alloc(u8, @intCast(len)) catch return .{ .failed = .io };
        const n = file.readPositionalAll(d.io, buf, 0) catch return .{ .failed = .io };
        if (n != len) return .{ .failed = .io };
        return .{ .bytes = buf };
    }

    fn finish(d: *Driver, t: *Task) void {
        if (t.command == .wait) {
            if (t.conn) |c| c.state = .sleeping else d.complete(t, .disconnect);
            return;
        }
        d.free.set(t.slot);
        const c = t.conn orelse return t.storage.release(d);
        c.task = null;
        c.storage = t.storage;
        if (t.command == .drop) return c.close(d);
        const time = now(d.io);
        if (time >= c.deadline) return c.reject(.gateway_timeout, time);
        const reply = t.command.reply;
        if (reply.status == .no_content or reply.status == .not_modified) c.head.keep = false;
        c.output = .response(&c.headers, c.head.version, c.head.keep, std.mem.eql(u8, c.head.request.method, "HEAD"), reply);
        c.state = .writing;
        c.deadline += 1000;
        // Try the common small response immediately rather than polling again.
        c.write(d, time);
    }

    fn run(d: *Driver, listener: posix.fd_t) !void {
        var sockets: [max_connections]*Connection = undefined;
        var count: usize = 0;
        defer {
            stopping.store(true, .release);
            d.clock.store(std.math.maxInt(i64), .monotonic);
            for (sockets[0..count]) |c| {
                if (c.state != .closed) c.close(d);
                d.gpa.destroy(c);
            }
            while (d.free.count() != Host.capacity) d.finish(d.done.getOneUncancelable(d.io) catch unreachable);
            std.debug.assert(d.uploads == 0 and d.replies.load(.monotonic) == 0);
        }
        var poll = try Poller.init();
        defer poll.deinit();
        var accept: Poller.Watch = .{ .fd = listener };
        var done: Poller.Watch = .{ .fd = d.pipe[0] };
        var retry: i64 = 0;
        while (!stopping.load(.acquire)) {
            const start = now(d.io);
            var wake = start + 50;
            try poll.watch(&accept, if (start >= retry) posix.POLL.IN else 0);
            try poll.watch(&done, posix.POLL.IN);
            var live: usize = 0;
            for (sockets[0..count]) |c| {
                if (c.state == .closed) {
                    d.gpa.destroy(c);
                    continue;
                }
                wake = @min(wake, c.deadline);
                if (c.state == .sleeping) wake = @min(wake, c.task.?.command.wait.op.wake_at);
                const events: i16 = switch (c.state) {
                    .head, .body => posix.POLL.IN,
                    .interim, .writing => posix.POLL.OUT,
                    else => 0,
                };
                poll.watch(&c.socket, events) catch {
                    c.close(d);
                    d.gpa.destroy(c);
                    continue;
                };
                sockets[live] = c;
                live += 1;
            }
            count = live;
            try poll.wait(@intCast(@max(0, wake - start)));
            const time = now(d.io);
            d.clock.store(time, .monotonic);
            for (sockets[0..count]) |c| c.ready(d, c.socket.revents, time);
            if (done.revents != 0) {
                var bytes: [Host.capacity]u8 = undefined;
                _ = try posix.read(d.pipe[0], &bytes);
                var batch: [Host.capacity]*Task = undefined;
                const n = try d.done.get(d.io, &batch, 0);
                for (batch[0..n]) |t| d.finish(t);
            }
            if (accept.revents == 0) continue;
            for (0..32) |_| {
                const fd = sys.accept(listener, null, null);
                switch (posix.errno(fd)) {
                    .SUCCESS => {},
                    .INTR, .CONNABORTED => continue,
                    .AGAIN => break,
                    .MFILE, .NFILE, .NOBUFS, .NOMEM => {
                        retry = time + 50;
                        break;
                    },
                    else => |err| return posix.unexpectedErrno(err),
                }
                if (count == max_connections) {
                    _ = sys.close(fd);
                    continue;
                }
                nonblock(fd) catch {
                    _ = sys.close(fd);
                    continue;
                };
                const c = d.gpa.create(Connection) catch {
                    _ = sys.close(fd);
                    continue;
                };
                c.* = .{ .socket = .{ .fd = fd }, .deadline = time + idle_ms, .storage = .{ .arena = .init(d.gpa) } };
                sockets[count] = c;
                count += 1;
            }
        }
    }
};

fn check(err: posix.E) !void {
    return switch (err) {
        .SUCCESS => {},
        .ADDRINUSE => error.AddressInUse,
        .ACCES => error.AccessDenied,
        else => posix.unexpectedErrno(err),
    };
}

fn nonblock(fd: posix.fd_t) !void {
    const flags = sys.fcntl(fd, posix.F.GETFL, @as(c_int, 0));
    try check(posix.errno(flags));
    try check(posix.errno(sys.fcntl(fd, posix.F.SETFL, flags | (1 << @bitOffsetOf(posix.O, "NONBLOCK")))));
    try check(posix.errno(sys.fcntl(fd, posix.F.SETFD, @as(c_int, posix.FD_CLOEXEC))));
}

// A keep-alive client leaves the port in TIME_WAIT when we stop. Io.net can
// only allow a restart by also setting SO_REUSEPORT, which would let two
// servers share the port and split its connections.
fn listen(io: Io, port: u16) !Io.net.Server {
    const rc = sys.socket(posix.AF.INET, posix.SOCK.STREAM, 0);
    try check(posix.errno(rc));
    var socket = Io.net.Socket{ .handle = @intCast(rc), .address = .{ .ip4 = .loopback(port) } };
    errdefer socket.close(io);
    try nonblock(socket.handle);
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
    var pipe: [2]posix.fd_t = undefined;
    try check(posix.errno(sys.pipe(&pipe)));
    defer for (pipe) |fd| {
        _ = sys.close(fd);
    };
    for (pipe) |fd| try nonblock(fd);
    const tasks = try gpa.alloc(Task, Host.capacity);
    defer gpa.free(tasks);
    // One outstanding message per task. No producer needs to wait for space,
    // including a cancellation or file completion during shutdown.
    var inbox: [Host.capacity]*Task = undefined;
    var reads: [Host.capacity]*Task = undefined;
    var done: [Host.capacity]*Task = undefined;
    var d = Driver{
        .io = io,
        .gpa = gpa,
        .files = files,
        .clock = &host.service.clock,
        .queued = &host.service.queued,
        .tasks = tasks,
        .inbox = .init(&inbox),
        .reads = .init(&reads),
        .done = .init(&done),
        .pipe = pipe,
    };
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
        d.reads.close(io);
        workers.await(io) catch {};
    }
    for (0..4) |_| try workers.concurrent(io, Driver.worker, .{&d});
    std.log.info("Wisp HTTP listening on {f}", .{listener.socket.address});
    try d.run(listener.socket.handle);
}
