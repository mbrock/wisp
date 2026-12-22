//! Dispatch experiment only. Hand-assembled SUMMARIZE from changes.wisp,
//! assuming the original definitions and no observation inside the loop.
const std = @import("std");
const W = @import("wisp.zig");
const Step = @import("step.zig");
const Sexp = @import("sexp.zig");
const Profile = @import("profile.zig");
pub const wisp_profile = @import("build_options").semantic_profile;

const Op = enum(u8) { count, if_nil, head, tail, add, if_lt, move, jump, recur, list };
const Instruction = struct { op: Op, a: u8, b: u8 = 0, c: u8 = 0 };

// r0..4 = rows, added, deleted, large, biggest. r5..8 = row, a, d, size.
// Keep the original bindings intact until all five arguments succeed.
const program = [_]Instruction{
    .{ .op = .count, .a = 0 }, // SUMMARIZE
    .{ .op = .count, .a = 1 }, // inlined NIL?
    .{ .op = .if_nil, .a = 0, .b = 19 },
    .{ .op = .head, .a = 5, .b = 0 },
    .{ .op = .head, .a = 6, .b = 5 },
    .{ .op = .tail, .a = 7, .b = 5 },
    .{ .op = .head, .a = 7, .b = 7 },
    .{ .op = .add, .a = 8, .b = 6, .c = 7 },
    .{ .op = .tail, .a = 11, .b = 0 },
    .{ .op = .add, .a = 12, .b = 1, .c = 6 },
    .{ .op = .add, .a = 13, .b = 2, .c = 7 },
    .{ .op = .move, .a = 14, .b = 3 },
    .{ .op = .if_lt, .a = 8, .b = 9, .c = 14 },
    .{ .op = .add, .a = 14, .b = 3, .c = 10 },
    .{ .op = .if_lt, .a = 4, .b = 8, .c = 17 },
    .{ .op = .move, .a = 15, .b = 4 },
    .{ .op = .jump, .a = 18 },
    .{ .op = .move, .a = 15, .b = 8 },
    .{ .op = .recur, .a = 11, .b = 5 },
    .{ .op = .list, .a = 1, .b = 4 },
};

fn integer(x: u32) !i31 {
    if (W.tagOf(x) != .int) return error.NotFixnum;
    return @bitCast(@as(u31, @intCast(x)));
}

noinline fn execute(h: *W.Heap, code: []const Instruction, rows: u32, functions: [2]u32, history: [][9]u32) !u32 {
    var r = [_]u32{ rows, 0, 0, 0, 0, W.nil, W.nil, W.nil, W.nil, 100, 1 } ++ @as([5]u32, @splat(W.nil));
    var pc: usize = 0;
    var depth: usize = 0;
    while (true) {
        const i = code[pc];
        pc += 1;
        switch (i.op) {
            .count => {
                const cnt = try h.getptr(.fun, .cnt, functions[i.a]);
                cnt.* += 1;
            },
            .if_nil => if (r[i.a] == W.nil) {
                pc = i.b;
            },
            .head, .tail => {
                const pair = r[i.b];
                if (pair != W.nil and W.tagOf(pair) != .duo) return error.NotPair;
                r[i.a] = if (pair == W.nil) W.nil else if (i.op == .head)
                    try h.get(.duo, .car, pair)
                else
                    try h.get(.duo, .cdr, pair);
            },
            .add => {
                const sum = try std.math.add(i31, try integer(r[i.b]), try integer(r[i.c]));
                r[i.a] = @as(u31, @bitCast(sum));
            },
            .if_lt => if (try integer(r[i.a]) < try integer(r[i.b])) {
                pc = i.c;
            },
            .move => r[i.a] = r[i.b],
            .jump => pc = i.a,
            .recur => {
                // Each nested LET leaves a singleton DO visible to KTX-ENV.
                if (depth == history.len) return error.FullHistory;
                history[depth] = r[0..9].*;
                depth += 1;
                @memcpy(r[0..i.b], r[i.a..][0..i.b]);
                pc = 0;
            },
            .list => {
                if (depth != history.len) return error.ShortHistory;
                return W.list(h, r[i.a..][0..i.b]);
            },
        }
    }
}

fn answer(h: *W.Heap, value: u32) ![4]u32 {
    if (try W.length(h, value) != 4) return error.BadResult;
    var words: [4]u32 = undefined;
    try W.listItemsIntoSlice(h, value, &words);
    for (words) |x| _ = try integer(x);
    return words;
}

pub fn main(init: std.process.Init) !void {
    const tmp = init.arena.allocator();
    var args = try init.minimal.args.iterateAllocator(tmp);
    _ = args.skip();
    const path = args.next() orelse return error.MissingScript;
    const n = try std.fmt.parseInt(u32, args.next() orelse return error.MissingCount, 10);
    if (n == 0) return error.ZeroCount;
    const src = try std.Io.Dir.cwd().readFileAlloc(init.io, path, tmp, .limited(1 << 20));
    var h = try W.Heap.fromEmbeddedCore(init.gpa, init.io);
    defer h.deinit();
    const expected = try answer(&h, try h.load(src));
    const invocation = try std.fmt.allocPrint(tmp, "(refresh {d})", .{n});
    var run = Step.initRun(try Sexp.read(&h, invocation));
    const Clock = std.Io.Clock.awake;
    Profile.reset();
    const start = Clock.now(init.io).nanoseconds;
    const result = try Step.evaluate(&h, &run, 0);
    const source_ns = Clock.now(init.io).nanoseconds - start;
    const stats = Profile.stats;
    if (!std.meta.eql(expected, try answer(&h, result))) return error.WrongSourceResult;

    // Resolve after the source run, which may move every pointer. No GC
    // or guest reentry in the kernel. Hide instruction contents from LLVM.
    const rows = try h.get(.sym, .val, try h.intern("*CHANGES*", h.base));
    const len = try W.length(&h, rows);
    const code = try tmp.dupe(Instruction, &program);
    std.mem.doNotOptimizeAway(code.ptr);
    var functions: [2]u32 = undefined;
    var counts: [2]u32 = undefined;
    for ([_][]const u8{ "SUMMARIZE", "NIL?" }, 0..) |name, i| {
        functions[i] = try h.get(.sym, .fun, try h.intern(name, h.base));
        counts[i] = try h.get(.fun, .cnt, functions[i]);
    }
    const history = try tmp.alloc([9]u32, len);
    const begin = Clock.now(init.io).nanoseconds;
    for (0..n) |_| {
        const value = try execute(&h, code, rows, functions, history);
        std.mem.doNotOptimizeAway(history.ptr);
        if (!std.meta.eql(expected, try answer(&h, value))) return error.WrongKernelResult;
    }
    const kernel_ns = Clock.now(init.io).nanoseconds - begin;
    var cursor = rows;
    for (history) |saved| {
        if (saved[0] != cursor or saved[5] != try h.get(.duo, .car, cursor)) return error.WrongHistory;
        cursor = try h.get(.duo, .cdr, cursor);
    }
    for (functions, counts) |f, before| {
        if (try h.get(.fun, .cnt, f) - before != (len + 1) * n) return error.WrongCallCount;
    }
    var buf: [1024]u8 = undefined;
    var stdout = std.Io.File.stdout().writerStreaming(init.io, &buf);
    try stdout.interface.print("{f}\n", .{std.json.fmt(.{
        .rows = len,
        .jobs = n,
        .source_ns = source_ns,
        .kernel_ns = kernel_ns,
        .answer = expected,
        .source_profile = if (wisp_profile) .{
            .steps = stats.evaluator_steps,
            .frames = stats.allocations[@backingInt(W.Tag.ktx)],
            .captures = stats.continuation_captures,
            .collections = stats.gc_count,
            .gc_ns = stats.gc_nanoseconds,
            .entries = stats.bytecode_entries,
            .exits = stats.bytecode_exits,
            .plans = stats.bytecode_plans,
            .compile_ns = stats.bytecode_compile_ns,
            .peak_capacity = stats.bytecode_peak_capacity,
        } else null,
    }, .{})});
    try stdout.interface.flush();
}
