//! Direct heap experiments. No evaluator, semantic counters or parsing in timers.
const std = @import("std");
const W = @import("wisp.zig");
const Tidy = @import("tidy.zig");
const Tape = @import("tape.zig");
const nil = W.nil;
const Bench = @This();

io: std.Io,
orb: W.Orb,
out: *std.Io.Writer,

fn now(b: Bench) i96 {
    return std.Io.Clock.awake.now(b.io).nanoseconds;
}

fn report(b: Bench, name: []const u8, units: usize, ns: i96, result: u64) !void {
    try b.out.print("{{\"benchmark\":\"{s}\",\"units\":{d},\"elapsed_ns\":{d},\"check\":{d}}}\n", .{ name, units, ns, result });
}

fn check(ok: bool) !void {
    if (!ok) return error.WrongResult;
}

fn collect(h: *W.Heap, root: *u32) !void {
    var roots = [_]*u32{root};
    try Tidy.gc(h, &roots);
}

noinline fn walk(h: *W.Heap, root: u32, comptime both: bool) !u64 {
    if (!both) return try W.length(h, root);
    var p = root;
    var sum: u64 = 0;
    while (p != nil) {
        const pair = try h.row(.duo, p);
        sum += pair.car;
        p = pair.cdr;
    }
    return sum;
}

fn lists(b: Bench, random: std.Random) !void {
    const n = 1 << 19;
    var h = try W.Heap.init(b.orb, b.io, .e0);
    defer h.deinit();
    const order = try b.orb.alloc(u32, n);
    defer b.orb.free(order);
    try h.vat.duo.list.ensureTotalCapacity(b.orb, n + h.vat.duo.list.len);
    var root = nil;
    const start = b.now();
    for (0..n) |i| root = try h.cons(@intCast(i), root);
    try b.report("cons-reserved", n, b.now() - start, root);
    var p = root;
    for (order) |*v| {
        v.* = p;
        p = try h.get(.duo, .cdr, p);
    }
    inline for (.{ "linear", "shuffled", "copied" }, 0..) |phase, j| {
        if (j == 1) {
            random.shuffle(u32, order);
            root = nil;
            for (order, 0..) |q, i| {
                try h.put(.duo, q, .{ .car = @intCast(i), .cdr = root });
                root = q;
            }
        } else if (j == 2) {
            const before = b.now();
            try collect(&h, &root);
            try b.report("copy-shuffled", n, b.now() - before, h.bytesize());
        }
        inline for (.{ false, true }) |both| {
            const expected = if (both) n * (n - 1) / 2 else n;
            try check(try walk(&h, root, both) == expected);
            var ns: i96 = 0;
            for (0..4) |_| {
                const t = b.now();
                const result = try walk(&h, root, both);
                ns += b.now() - t;
                try check(result == expected);
            }
            try b.report((if (both) "sum-" else "cdr-") ++ phase, 4 * n, ns, expected);
        }
    }
}

fn makeTree(h: *W.Heap, depth: u32) !u32 {
    if (depth == 0) return nil;
    return h.cons(try makeTree(h, depth - 1), try makeTree(h, depth - 1));
}

fn dfs(h: *W.Heap, p: u32) !usize {
    if (p == nil) return 0;
    const pair = try h.row(.duo, p);
    return 1 + try dfs(h, pair.car) + try dfs(h, pair.cdr);
}

fn trees(b: Bench) !void {
    var h = try W.Heap.init(b.orb, b.io, .e0);
    defer h.deinit();
    var root = try makeTree(&h, 19);
    const n = (1 << 19) - 1;
    inline for (.{ "dfs-postorder", "dfs-copied" }, 0..) |name, i| {
        if (i == 1) try collect(&h, &root);
        try check(try dfs(&h, root) == n);
        const t = b.now();
        for (0..8) |_| try check(try dfs(&h, root) == n);
        try b.report(name, n * 8, b.now() - t, n);
    }
}

fn survival(b: Bench, comptime percent: usize, reserve: bool) !void {
    const n = 400000;
    const live = n * percent / 100;
    var h = try W.Heap.init(b.orb, b.io, .e0);
    defer h.deinit();
    var root = nil;
    for (0..live) |i| root = try h.cons(@intCast(i), root);
    // Same spine survives eight flips. Replenish discarded cells outside GC.
    for (0..8) |i| {
        for (live..n) |k| _ = try h.cons(@intCast(k), nil);
        const t = b.now();
        if (reserve) {
            // Oracle control: same traversal, one allocation for surviving pairs.
            var gc = try Tidy.init(&h);
            try gc.new.vat.duo.list.ensureTotalCapacity(b.orb, live + 128);
            try gc.root();
            try gc.move(&root);
            try gc.scan();
            h = gc.done();
        } else try collect(&h, &root);
        const dt = b.now() - t;
        try check(try walk(&h, root, true) == live * (live - 1) / 2);
        var buf: [40]u8 = undefined;
        const name = try std.fmt.bufPrint(&buf, "{s}-{d}-{d}", .{ if (reserve) "oracle" else "gc", percent, i });
        try b.report(name, live, dt, h.bytesize() - h.v08.items.len);
    }
}

fn symbols(b: Bench, random: std.Random) !void {
    var h = try W.Heap.init(b.orb, b.io, .e0);
    defer h.deinit();
    var names: [2048][8]u8 = undefined;
    var ids: [names.len]u32 = undefined;
    for (&names, &ids, 0..) |*name, *id, i| {
        _ = try std.fmt.bufPrint(name, "NAME{d:0>4}", .{i});
        id.* = try h.intern(name, h.base);
    }
    var probes: [4096]u16 = undefined;
    for (&probes) |*i| i.* = random.uintLessThan(u16, names.len);
    const t = b.now();
    for (probes) |i| try check(try h.intern(&names[i], h.base) == ids[i]);
    try b.report("intern-hit", probes.len, b.now() - t, h.vat.sym.list.len);
}

// Count frames at a particular call site, as in a debugger's inverted index.
noinline fn select(h: *W.Heap, needle: u32) u32 {
    const tab = h.tab(.ktx);
    var count: u32 = 0;
    for (0..tab.list.len) |i| count += @intFromBool(tab.cell(.fun, i).* == needle);
    return count;
}

noinline fn selectVector(h: *W.Heap, needle: u32) u32 {
    const V = @Vector(16, u32);
    const tab = h.tab(.ktx);
    const target: V = @splat(needle);
    var counts: V = @splat(0);
    var i: usize = 0;
    while (i + 16 <= tab.list.len) : (i += 16) {
        var values: V = undefined;
        inline for (0..16) |j| values[j] = tab.cell(.fun, i + j).*;
        counts += @select(u32, values == target, @as(V, @splat(1)), @as(V, @splat(0)));
    }
    var count = @reduce(.Add, counts);
    while (i < tab.list.len) : (i += 1) count += @intFromBool(tab.cell(.fun, i).* == needle);
    return count;
}

noinline fn unwind(h: *W.Heap, root: u32, comptime all: bool) !u64 {
    var p = root;
    var sum: u64 = 0;
    while (p != W.top) {
        if (all) {
            const r = try h.row(.ktx, p);
            sum += r.fun + r.env + r.acc + r.arg;
            p = r.hop;
        } else {
            sum += 1;
            p = try h.get(.ktx, .hop, p);
        }
    }
    return sum;
}

fn frames(b: Bench) !void {
    var h = try W.Heap.init(b.orb, b.io, .e0);
    defer h.deinit();
    const n = 1 << 20;
    try h.vat.ktx.list.ensureTotalCapacity(b.orb, n);
    var root = W.top;
    const start = b.now();
    for (0..n) |i| {
        const x: u32 = @intCast(i);
        root = try h.new(.ktx, .{ .hop = root, .fun = x % 32, .env = x, .acc = x % 4, .arg = 3 });
    }
    try b.report("frame-reserved", n, b.now() - start, root);
    inline for (.{ false, true }) |all| {
        const expected = if (all) n * (n - 1 + 31 + 3 + 6) / 2 else n;
        try check(try unwind(&h, root, all) == expected);
        var ns: i96 = 0;
        for (0..4) |_| {
            const t = b.now();
            const result = try unwind(&h, root, all);
            ns += b.now() - t;
            try check(result == expected);
        }
        try b.report(if (all) "frame-all" else "frame-hop", n * 4, ns, expected);
    }
    const t = b.now();
    for (0..32) |needle| try check(select(&h, @intCast(needle)) == n / 32);
    try b.report("frame-query", n * 32, b.now() - t, n / 32);
    const vector_start = b.now();
    for (0..32) |needle| try check(selectVector(&h, @intCast(needle)) == n / 32);
    try b.report("frame-vector", n * 32, b.now() - vector_start, n / 32);
    const tape = try b.orb.alloc(u8, Tape.byteSize(&h));
    defer b.orb.free(tape);
    _ = try Tape.writeToMemory(&h, tape);
    const before = b.now();
    for (0..4) |_| {
        try check(try Tape.writeToMemory(&h, tape) == tape.len);
        std.mem.doNotOptimizeAway(tape.ptr);
    }
    try b.report("frame-tape", tape.len * 4, b.now() - before, std.hash.Wyhash.hash(0, tape));
}

pub fn main(init: std.process.Init) !void {
    var args = try init.minimal.args.iterateAllocator(init.gpa);
    defer args.deinit();
    _ = args.skip();
    const seed = try std.fmt.parseInt(u64, args.next() orelse "1", 10);
    var prng = std.Random.DefaultPrng.init(seed);
    var buf: [4096]u8 = undefined;
    var out = std.Io.File.stdout().writerStreaming(init.io, &buf);
    const b: Bench = .{ .io = init.io, .orb = init.gpa, .out = &out.interface };
    try b.lists(prng.random());
    try b.trees();
    try b.symbols(prng.random());
    inline for (.{ 1, 10, 50, 90 }) |percent| {
        try b.survival(percent, seed % 2 == 0);
        try b.survival(percent, seed % 2 != 0);
    }
    try b.frames();
    try b.out.flush();
}
