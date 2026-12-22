const std = @import("std");
const Host = @import("host.zig");
const Tape = @import("tape.zig");
const Tidy = @import("tidy.zig");
const W = @import("wisp.zig");
const t = std.testing;

// DEFUN prints to stdout, which belongs to Zig's test protocol.
const engine_setup = "(set-symbol-function! 'print (fn (x &optional stream) x))\n";

test "host: Lisp engines and scheduling with a deterministic clock" {
    var h = try W.Heap.fromEmbeddedCore(t.allocator, t.io);
    defer h.deinit();
    try t.expectEqual(42, try h.load(engine_setup ++ @embedFile("lisp/engine-test.wisp")));
}

test "host: one tape forks a sliced loop and a suspended recovery decision" {
    var h = try W.Heap.fromEmbeddedCore(t.allocator, t.io);
    defer h.deinit();
    _ = try h.load(engine_setup ++ @embedFile("lisp/recovery.wisp"));
    _ = try h.load(
        \\(defun climb (n) (if (< n 1000) (climb (+ n 1)) n))
        \\(defvar *cpu* (make-engine (fn () (climb 0))))
        \\(gc)
        \\(assert (eq? :paused (advance! *cpu* 512)))
        \\(assert (< 1 (function-call-count #'climb)))
    );
    const bytes = try t.allocator.alloc(u8, Tape.byteSize(&h));
    defer t.allocator.free(bytes);
    _ = try Tape.writeToMemory(&h, bytes);
    for ([_][]const u8{
        "(assert (eq? 42 (decide! :use-receipt)))",
        "(assert (eq? :stopped (decide! :stop)))",
    }) |decision| {
        var clone = try Tape.loadFromMemory(t.allocator, t.io, bytes);
        defer clone.deinit();
        _ = try clone.load(decision);
        try t.expectEqual(1000, try clone.load(
            \\(defun finish (job) (when (eq? :paused (advance! job 512)) (finish job)))
            \\(finish *cpu*)
            \\(assert (not (current-question *panel*)))
            \\(assert (eq? (function-call-count #'reconcile) 1))
            \\(assert (eq? (function-call-count #'climb) 1001))
            \\(engine-value *cpu*)
        ));
    }
}

fn start(slot: usize, path: []const u8) Host.Event {
    return .{ .admit = .{ .slot = slot, .request = .{ .path = path, .deadline = 100 } } };
}

fn finish(ticket: Host.Ticket, outcome: Host.Outcome) Host.Event {
    return .{ .complete = .{ .ticket = ticket, .outcome = outcome } };
}

test "host: interleave actual routes through GC, live edit, I/O error and a second wait" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 1, &.{"file"},
        \\(defroute ("GET" "data" id)
        \\  (add-header! "x-id" id)
        \\  (let ((bytes (asset-bytes *assets* "file")))
        \\    (sleep-ms 7)
        \\    (set-response-body! (string-append (request-path) bytes))))
        \\(defroute ("GET" "denied")
        \\  (try (asset-bytes (cons nil nil) "file")
        \\    (catch (e k) (when (equal? e '(:host-error :denied)) (set-response-status! 403)))))
    );
    defer host.heap.deinit();
    const first = (try host.turn(a, 0, start(0, "/data/a"))).wait;
    try t.expectEqual(0, first.op.read);
    const second = (try host.turn(a, 1, start(1, "/denied"))).wait;
    try t.expectEqual(.denied, second.op.reject);
    try t.expectError(error.Busy, host.turn(a, 1, start(1, "/")));
    _ = try host.heap.load("(defroute (\"GET\" \"data\" \"a\") (set-response-body! \"new\"))");
    const edited = (try host.turn(a, 2, start(2, "/data/a"))).reply;
    try t.expectEqualStrings("new", edited.body);
    try t.expectEqual(.forbidden, (try host.turn(a, 3, finish(second.ticket, .{ .failed = .denied }))).reply.status);
    host.heap.gc_budget = 0;
    const next = (try host.turn(a, 10, finish(first.ticket, .{ .bytes = "\x00\xff" }))).wait;
    try t.expectEqual(17, next.op.wake_at);
    try t.expect((try host.turn(a, 11, finish(first.ticket, .disconnect))) == .drop);
    try t.expect((try host.turn(a, 16, finish(next.ticket, .elapsed))) == .drop);
    try Tidy.gc(&host.heap, &.{});
    const reply = (try host.turn(a, 17, finish(next.ticket, .elapsed))).reply;
    try Tidy.gc(&host.heap, &.{});
    try t.expectEqualStrings("/data/a\x00\xff", reply.body);
    try t.expectEqualStrings("a", reply.headers[0].value);
    try t.expect((try host.turn(a, 18, finish(next.ticket, .elapsed))) == .drop);
    try t.expectEqual(0, host.heap.pins.count());
}

test "host: expired and disconnected requests cannot reach a reused slot" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 2, &.{},
        \\(defroute ("GET" "") (sleep-ms 500) (set-response-body! "late"))
        \\(defroute ("GET" "bad") (add-header! "Transfer-Encoding" "chunked"))
        \\(defroute ("GET" "save") (call #'save))
    );
    defer host.heap.deinit();
    const old = (try host.turn(a, 0, start(0, "/"))).wait.ticket;
    try t.expect((try host.turn(a, 1, finish(old, .disconnect))) == .drop);
    const current = (try host.turn(a, 2, start(0, "/"))).wait.ticket;
    try t.expect((try host.turn(a, 3, finish(old, .disconnect))) == .drop);
    var stale = current;
    stale.epoch = 1;
    try t.expect((try host.turn(a, 4, finish(stale, .disconnect))) == .drop);
    try t.expectEqual(.gateway_timeout, (try host.turn(a, 100, finish(current, .elapsed))).reply.status);
    try t.expectError(error.BadHeader, host.turn(a, 0, start(0, "/bad")));
    try t.expectEqual(.internal_server_error, (try host.turn(a, 0, start(0, "/save"))).reply.status);
    try t.expectEqual(.not_found, (try host.turn(a, 0, start(0, "/missing"))).reply.status);
    for (host.roots[host.roots.len - 3 * Host.capacity ..]) |word| try t.expectEqual(W.nil, word);
}

test "host: a failure describes even a cyclic condition for the log only" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 4, &.{},
        \\(defroute ("GET" "cycle") (let ((x (vector 1))) (vector-set! x 0 x) (error 'cyclic x)))
        \\(defroute ("GET" "ok") (set-response-body! "ok"))
    );
    defer host.heap.deinit();
    const cyclic = (try host.turn(a, 0, start(0, "/cycle"))).reply;
    try t.expect(std.mem.startsWith(u8, cyclic.failure.?, "(CYCLIC #<#<#<"));
    try t.expectEqualStrings("Internal Server Error", cyclic.body);
    const ok = (try host.turn(a, 0, start(0, "/ok"))).reply;
    try t.expectEqualStrings("ok", ok.body);
    try t.expectEqual(null, ok.failure);
}

test "host: a runaway request fails alone and Lisp cannot catch it" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 3, &.{"file"},
        \\(defun spin () (spin))
        \\(defun eat (x) (eat (cons x x)))
        \\(defun safely (f) (try (call f) (catch (e k) (set-response-body! "caught"))))
        \\(defroute ("GET" "spin") (safely #'spin))
        \\(defroute ("GET" "late") (asset-bytes *assets* "file") (safely #'spin))
        \\(defroute ("GET" "eat") (safely (fn () (eat nil))))
        \\(defroute ("GET" "ok") (set-response-body! "ok"))
    );
    defer host.heap.deinit();
    const parked = (try host.turn(a, 0, start(1, "/late"))).wait.ticket;
    const clock = &host.service.clock;
    clock.store(100, .monotonic);
    const spun = (try host.turn(a, 0, start(0, "/spin"))).reply;
    try t.expectEqual(.gateway_timeout, spun.status);
    try t.expectEqualStrings("Interrupted", spun.failure.?);
    try t.expectEqual(.gateway_timeout, (try host.turn(a, 0, finish(parked, .{ .bytes = "x" }))).reply.status);
    clock.store(99, .monotonic);
    try t.expectEqualStrings("ok", (try host.turn(a, 0, start(0, "/ok"))).reply.body);

    host.service.max_bytes = host.heap.bytesize() + 4 * 1024 * 1024;
    const ate = (try host.turn(a, 0, start(0, "/eat"))).reply;
    try t.expectEqual(.internal_server_error, ate.status);
    try t.expectEqualStrings("HeapLimit", ate.failure.?);
    try t.expect(host.heap.bytesize() < host.service.max_bytes / 2);
    try t.expectEqualStrings("ok", (try host.turn(a, 0, start(0, "/ok"))).reply.body);
}

test "host: yield between effects, move the run, and resume each call exactly once" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 5, &.{"file"},
        \\(defun count-down (n acc) (if (< n 1) acc (count-down (- n 1) (+ acc 1))))
        \\(defun mark () 17)
        \\(defun compute () (+ (mark) (count-down 9000 0)))
        \\(defroute ("GET" "work")
        \\  (let ((prefix (asset-bytes *assets* "file")))
        \\    (let ((result (compute)))
        \\      (sleep-ms 3)
        \\      (when (and (eq? result 9017) (eq? (function-call-count #'mark) 1)
        \\                 (eq? (function-call-count #'count-down) 9001))
        \\        (set-response-body! (string-append prefix (request-path)))))))
        \\(defroute ("GET" "ping") (set-response-body! (request-path)))
    );
    defer host.heap.deinit();
    const read = (try host.turn(a, 0, start(0, "/work"))).wait;
    try t.expect(read.op == .read);
    try t.expect((try host.turn(a, 1, finish(read.ticket, .ready))) == .drop);
    host.service.queued.store(1, .monotonic);
    var wait = (try host.turn(a, 1, finish(read.ticket, .{ .bytes = "file:" }))).wait;
    try t.expect(wait.op == .yield);
    try t.expect((try host.turn(a, 1, finish(wait.ticket, .elapsed))) == .drop);
    try t.expectError(error.Busy, host.turn(a, 1, start(0, "/ping")));
    try Tidy.gc(&host.heap, &.{});
    host.heap.gc_budget = 0;
    try t.expectEqualStrings("/ping", (try host.turn(a, 2, start(1, "/ping"))).reply.body);
    const first = wait.ticket;
    wait = (try host.turn(a, 3, finish(first, .ready))).wait;
    try t.expect(wait.op == .yield);
    try t.expect((try host.turn(a, 3, finish(first, .ready))) == .drop);
    // With no competition, even a long computation runs to its next effect.
    host.service.queued.store(0, .monotonic);
    wait = (try host.turn(a, 4, finish(wait.ticket, .ready))).wait;
    try t.expectEqual(7, wait.op.wake_at);
    const reply = (try host.turn(a, 7, finish(wait.ticket, .elapsed))).reply;
    try t.expectEqualStrings("file:/work", reply.body);
}

test "host: a yielded turn retains its deadline and can be cancelled before slot reuse" {
    var arena = std.heap.ArenaAllocator.init(t.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var host: Host = undefined;
    try host.init(t.allocator, t.io, 6, &.{},
        \\(defun spin () (spin))
        \\(defroute ("GET" "spin") (try (spin) (catch (e k) (set-response-body! "caught"))))
        \\(defroute ("GET" "nested") (advance! (make-engine #'spin) 1000000) (set-response-body! "escaped"))
        \\(defroute ("GET" "ok") (set-response-body! "ok"))
    );
    defer host.heap.deinit();
    host.service.queued.store(1, .monotonic);
    const first = (try host.turn(a, 0, start(0, "/nested"))).wait;
    try t.expect(first.op == .yield);
    try t.expect(host.heap.driving == null and !host.heap.inhibit_gc);
    try Tidy.gc(&host.heap, &.{});
    try t.expectEqualStrings("ok", (try host.turn(a, 0, start(1, "/ok"))).reply.body);
    try t.expect((try host.turn(a, 1, finish(first.ticket, .disconnect))) == .drop);
    const second = (try host.turn(a, 2, start(0, "/spin"))).wait;
    try t.expect((try host.turn(a, 3, finish(first.ticket, .ready))) == .drop);
    const third = (try host.turn(a, 99, finish(second.ticket, .ready))).wait;
    try t.expectEqual(.gateway_timeout, (try host.turn(a, 100, finish(third.ticket, .ready))).reply.status);
    for (host.roots[host.roots.len - 3 * Host.capacity ..]) |word| try t.expectEqual(W.nil, word);
    try t.expectEqualStrings("ok", (try host.turn(a, 0, start(0, "/ok"))).reply.body);
}
