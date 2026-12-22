//! One owner, one turn per event. No clock, socket or worker can enter the heap.
const std = @import("std");
const W = @import("wisp.zig");
const Step = @import("step.zig");
const Tidy = @import("tidy.zig");
const Dump = @import("sexp-dump.zig");
const Host = @This();
const Allocator = std.mem.Allocator;
const Header = std.http.Header;
const nil = W.nil;

// Only admitted computations use these slots, including parked effects.
pub const capacity = 128;
pub const max_headers = 64;
pub const max_head = 16 * 1024;
pub const max_body = 1024 * 1024;
pub const max_response = 8 * 1024 * 1024;
pub const max_heap = 256 * 1024 * 1024;

pub const Request = struct {
    method: []const u8 = "GET",
    path: []const u8,
    query: []const u8 = "",
    headers: []const Header = &.{},
    body: []const u8 = "",
    deadline: i64,
};

pub const Response = struct {
    status: std.http.Status,
    headers: []const Header = &.{},
    body: []const u8 = "",
    /// Why the application failed, for the log. Never sent to the client.
    failure: ?[]const u8 = null,

    pub fn failed(reason: []const u8) Response {
        return .{ .status = .internal_server_error, .body = "Internal Server Error", .failure = reason };
    }
};

pub const Ticket = struct { epoch: u64, slot: usize, generation: u64 };
pub const Failure = enum { denied, invalid, io, too_large };
pub const Outcome = union(enum) { bytes: []const u8, elapsed, failed: Failure, ready, disconnect };
pub const Event = union(enum) {
    admit: struct { slot: usize, request: Request },
    complete: struct { ticket: Ticket, outcome: Outcome },
};
pub const Operation = union(enum) { read: usize, wake_at: i64, reject: Failure, yield };
pub const Command = union(enum) {
    wait: struct { ticket: Ticket, op: Operation },
    reply: Response,
    drop,
};

const Slot = struct {
    generation: u64 = 0,
    deadline: i64 = 0,
    pending: ?Operation = null,
};

// Keep identities and both halves of each wait in stable, traced storage.
// The scheduler must stay at its init address until the heap is destroyed.
const Root = enum(usize) { assets, entry, WAIT, DONE, FAILED, SLEEP, @"READ-ASSET" };
const fixed = std.meta.tags(Root).len;
heap: W.Heap,
epoch: u64,
names: []const []const u8,
slots: [capacity]Slot = @splat(.{}),
roots: [fixed + 3 * capacity]u32 = @splat(nil),
service: W.Heap.Service,

pub fn init(self: *Host, gpa: Allocator, io: std.Io, epoch: u64, names: []const []const u8, app: []const u8) !void {
    self.* = .{ .heap = try W.Heap.fromEmbeddedCore(gpa, io), .epoch = epoch, .names = names, .service = .{ .roots = &self.roots, .max_bytes = max_heap } };
    const h = &self.heap;
    errdefer h.deinit();
    h.service = &self.service;
    // A service has no stdout, so PRINT and WRITE go to stderr. DEFUN prints
    // every definition, so keep PRINT quiet until the application has loaded.
    _ = try h.load(
        \\(do (set-symbol-value! '*standard-output* :stderr)
        \\    (set-symbol-value! '%print #'print)
        \\    (set-symbol-value! '%quiet-print (fn (x &optional stream) x))
        \\    (set-symbol-function! 'print %quiet-print))
    );
    _ = try h.load(@embedFile("lisp/routes.wisp"));
    _ = try h.load(@embedFile("lisp/host.wisp"));
    _ = try h.load(app);
    _ = try h.load("(when (eq? #'print %quiet-print) (set-symbol-function! 'print %print))");
    self.roots[@backingInt(Root.assets)] = try h.cons(nil, nil);
    self.roots[@backingInt(Root.entry)] = try h.intern("%SERVE-REQUEST", h.base);
    inline for (.{ Root.WAIT, Root.DONE, Root.FAILED, Root.SLEEP, Root.@"READ-ASSET" }) |key|
        self.roots[@backingInt(key)] = try h.intern(@tagName(key), h.keywordPackage);
}

fn root(self: *Host, key: Root) u32 {
    return self.roots[@backingInt(key)];
}

fn saved(self: *Host, slot: usize) *[3]u32 {
    return self.roots[fixed + slot * 3 ..][0..3];
}

fn requestWord(h: *W.Heap, req: Request) !u32 {
    var headers = nil;
    var it = std.mem.reverseIterator(req.headers);
    while (it.next()) |header| {
        const name = try h.allocv08(header.name.len);
        _ = std.ascii.upperString(name.bytes, header.name);
        const pair = try h.cons(name.ptr, try h.newv08(header.value));
        headers = try h.cons(pair, headers);
    }
    return h.newv32(&.{ try h.newv08(req.method), try h.newv08(req.path), try h.newv08(req.query), headers, try h.newv08(req.body) });
}

fn invoke(h: *W.Heap, fun: u32, args: []const u32) !Step.Run {
    if (W.tagOf(fun) != .fun) return error.BadHandler;
    var run = Step.initRun(nil);
    var buf: [4096]u8 = undefined;
    var tmp = std.heap.BufferFirstAllocator.init(&buf, h.orb);
    var step = Step{ .heap = h, .run = &run, .tmp = tmp.allocator(), .allow_bytecode = true };
    try step.call(fun, try W.list(h, args), false);
    return run;
}

fn operation(self: *Host, word: u32, token: u32, now: i64) !Operation {
    if (W.tagOf(word) != .v32) return .{ .reject = .invalid };
    const op = try self.heap.v32view(word);
    if (op.len != 3) return .{ .reject = .invalid };
    if (op[0] == self.root(.SLEEP) and op[1] == token) {
        if (op[2] >= 1 << 30) return .{ .reject = .invalid };
        return .{ .wake_at = now +| op[2] };
    }
    if (op[0] == self.root(.@"READ-ASSET") and op[1] == self.root(.assets) and W.tagOf(op[2]) == .v08) {
        const name = try self.heap.v08slice(op[2]);
        for (self.names, 0..) |key, i| {
            if (std.mem.eql(u8, key, name)) return .{ .read = i };
        }
    }
    return .{ .reject = .denied };
}

fn deliver(h: *W.Heap, pair: [2]u32, outcome: Outcome) !Step.Run {
    switch (outcome) {
        .disconnect => unreachable,
        .ready => return h.row(.run, pair[0]),
        .elapsed => return invoke(h, pair[0], &.{nil}),
        .bytes => |bytes| return invoke(h, pair[0], &.{try h.newv08(bytes)}),
        .failed => |reason| {
            const code = try h.intern(switch (reason) {
                .denied => "DENIED",
                .invalid => "INVALID",
                .io => "IO",
                .too_large => "TOO-LARGE",
            }, h.keywordPackage);
            return invoke(h, pair[1], &.{ try h.intern("HOST-ERROR", h.keywordPackage), code });
        },
    }
}

/// Time is monotonic milliseconds. Input slices are borrowed only for this
/// turn. Reply storage belongs to the caller's request arena, never the heap.
pub fn turn(self: *Host, arena: Allocator, now: i64, event: Event) !Command {
    const h = &self.heap;
    const i = switch (event) {
        .admit => |a| a.slot,
        .complete => |c| c.ticket.slot,
    };
    if (i >= capacity) return .drop;
    const slot = &self.slots[i];
    const values = self.saved(i);
    switch (event) {
        .admit => |a| {
            if (slot.pending != null) return error.Busy;
            slot.deadline = a.request.deadline;
        },
        .complete => |c| {
            if (c.ticket.epoch != self.epoch or c.ticket.generation != slot.generation) return .drop;
            const op = slot.pending orelse return .drop;
            if (c.outcome != .disconnect and (op == .yield) != (c.outcome == .ready)) return .drop;
            if (c.outcome == .elapsed and (op != .wake_at or now < @min(op.wake_at, slot.deadline))) return .drop;
            if (c.outcome == .bytes and op != .read) return .drop;
            slot.pending = null;
        },
    }
    defer if (slot.pending == null) {
        values.* = @splat(nil);
    };
    if (event == .complete and event.complete.outcome == .disconnect) return .drop;
    if (now >= slot.deadline) return .{ .reply = .{ .status = .gateway_timeout } };
    self.service.remaining = W.Heap.Service.quantum;
    self.service.deadline = slot.deadline;
    defer self.service.deadline = std.math.maxInt(i64);
    const outcome = switch (event) {
        .admit => |a| blk: {
            values[0] = try h.cons(nil, nil);
            const fun = try h.get(.sym, .fun, self.root(.entry));
            break :blk invoke(h, fun, &.{ try requestWord(h, a.request), values[0], self.root(.assets) });
        },
        .complete => |c| blk: {
            const pair = values[1..3].*;
            values[1..3].* = @splat(nil);
            break :blk deliver(h, pair, c.outcome);
        },
    };
    var run = outcome catch |err| return self.abandon(err);
    const result = Step.evaluate(h, &run, 0) catch |err| switch (err) {
        // Save only heap words. Other turns may collect, edit live code or
        // reuse every slot in the bytecode cache before this one resumes.
        error.Yielded => return self.park(i, .yield, .{ try h.new(.run, run), nil }),
        else => return self.abandon(err),
    };
    if (W.tagOf(result) != .v32) return error.BadResult;
    const v = try h.v32view(result);
    if (v.len == 3 and v[0] == self.root(.DONE) and v[1] == values[0])
        return .{ .reply = try snapshot(h, arena, v[2]) };
    if (v.len == 3 and v[0] == self.root(.FAILED) and v[1] == values[0])
        return .{ .reply = .failed(try describe(h, arena, v[2])) };
    if (v.len != 4 or v[0] != self.root(.WAIT) or W.tagOf(v[2]) != .fun or W.tagOf(v[3]) != .fun)
        return error.BadResult;
    const op = try self.operation(v[1], values[0], now);
    return self.park(i, op, v[2..4].*);
}

fn park(self: *Host, i: usize, op: Operation, state: [2]u32) !Command {
    const slot = &self.slots[i];
    slot.generation = try std.math.add(u64, slot.generation, 1);
    self.saved(i)[1..3].* = state;
    slot.pending = op;
    return .{ .wait = .{ .op = op, .ticket = .{ .epoch = self.epoch, .slot = i, .generation = slot.generation } } };
}

fn abandon(self: *Host, err: anyerror) !Command {
    if (err != error.Interrupted and err != error.HeapLimit) return err;
    // The abandoned computation may have filled the heap.
    try Tidy.gc(&self.heap, &.{});
    var reply = Response.failed(@errorName(err));
    if (err == error.Interrupted) {
        reply.status = .gateway_timeout;
        reply.body = "";
    }
    return .{ .reply = reply };
}

pub fn validHeader(header: Header) bool {
    if (header.name.len == 0) return false;
    for (header.name) |c| {
        if (!std.ascii.isAlphanumeric(c) and std.mem.findScalar(u8, "!#$%&'*+-.^_`|~", c) == null) return false;
    }
    for (header.value) |c| if ((c < 32 and c != '\t') or c == 127) return false;
    return true;
}

/// A condition can be huge or cyclic, so stop at the end of the buffer.
fn describe(h: *W.Heap, arena: Allocator, condition: u32) ![]const u8 {
    var out = std.Io.Writer.fixed(try arena.alloc(u8, 1024));
    Dump.dump(h, &out, condition) catch |err| switch (err) {
        error.WriteFailed => return std.fmt.allocPrint(arena, "{s}...", .{out.buffered()}),
        else => return err,
    };
    return out.buffered();
}

fn popString(h: *W.Heap, list: *u32) ![]const u8 {
    if (W.tagOf(list.*) != .duo) return error.BadHeader;
    const pair = try h.row(.duo, list.*);
    list.* = pair.cdr;
    if (W.tagOf(pair.car) != .v08) return error.BadHeader;
    return h.v08slice(pair.car);
}

fn snapshot(h: *W.Heap, arena: Allocator, word: u32) !Response {
    if (W.tagOf(word) != .v32) return error.BadResponse;
    const v = try h.v32view(word);
    if (v.len != 3 or v[0] < 200 or v[0] > 599) return error.BadResponse;
    var list = v[1];
    var headers: std.ArrayList(Header) = .empty;
    var size: usize = 0;
    while (list != nil) {
        const name = try popString(h, &list);
        const value = try popString(h, &list);
        size += name.len + value.len + 4;
        if (headers.items.len >= max_headers or size > max_head or !validHeader(.{ .name = name, .value = value })) return error.BadHeader;
        for ([_][]const u8{ "content-length", "transfer-encoding", "connection", "upgrade", "keep-alive", "te", "trailer", "proxy-connection" }) |reserved| {
            if (std.ascii.eqlIgnoreCase(name, reserved)) return error.BadHeader;
        }
        try headers.append(arena, .{ .name = try arena.dupe(u8, name), .value = try arena.dupe(u8, value) });
    }
    if (v[2] != nil and W.tagOf(v[2]) != .v08) return error.BadResponse;
    const body = if (v[2] == nil) "" else try h.v08slice(v[2]);
    if (body.len > max_response) return error.BadResponse;
    if (body.len != 0 and (v[0] == 204 or v[0] == 205 or v[0] == 304)) return error.BadResponse;
    return .{ .status = @fromBackingInt(@intCast(v[0])), .headers = headers.items, .body = try arena.dupe(u8, body) };
}
