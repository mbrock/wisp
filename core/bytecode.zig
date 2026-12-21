//! Private register code for one evaluation. No heap object refers to it.
const std = @import("std");
const W = @import("wisp.zig");
const Step = @import("step.zig");
const Tidy = @import("tidy.zig");
const Jets = @import("jets.zig");
const Profile = @import("profile.zig");
const Heap = W.Heap;
const nil = W.nil;
const tag = W.tagOf;
const Allocator = std.mem.Allocator;

// These are limits on specialization, not limits on the language.
const max_args = 16;
const max_slots = 128;
const max_code = 512;
const max_functions = 64;
const max_frames = 2048;
const max_words = 32 * 1024;

const Op = enum {
    literal,
    move,
    lookup,
    branch,
    jump,
    charge,
    head,
    tail,
    add,
    sub,
    lt,
    eq,
    list,
    cons,
    typeof,
    symbol,
    string_eq,
    call,
    recur,
    ret,
    exit,
};
const Inst = struct {
    op: Op,
    dst: u8 = 0,
    a: u8 = 0,
    b: u8 = 0,
    steps: u8 = 1,
    imm: u32 = 0,
};

const Scope = struct { names: []u32, base: u8 };
const Pending = struct { fun: u32, base: u8, done: u8, arity: u8, rest: u32 };
const Init = struct { scope: Scope, index: u8, rest: u32, body: u32 };

// A path from function entry to a source observation point. Scope and
// frame events interleave so frames referring to one scope share its store.
const Path = ?*Recipe;
const Recipe = struct {
    parent: Path,
    item: union(enum) {
        scope: Scope,
        argument: Pending,
        conditional: struct { yes: u32, no: u32 },
        sequence: u32,
        initializer: Init,
    },
};

const Plan = struct {
    fun: u32,
    env: u32,
    exp: u32,
    params: []u32,
    live: bool = false,
    code: std.ArrayList(Inst) = .empty,
    paths: std.ArrayList(Path) = .empty,
};

const Program = struct {
    heap: *Heap,
    arena: Allocator,
    plans: [max_functions]Plan = undefined,
    count: u8 = 0,
    words: []u32,
    stack: []Frame,

    fn target(p: *Program, fun: u32, arity: usize) !?u8 {
        for (p.plans[0..p.count], 0..) |plan, i| {
            if (plan.fun == fun) return if (plan.params.len == arity) @intCast(i) else null;
        }
        if (p.count == max_functions) return null;
        const f = try p.heap.row(.fun, fun);
        var pars: [max_args]u32 = undefined;
        const n = try unpack(p.heap, f.par, &pars) orelse return null;
        if (n != arity) return null;
        for (pars[0..n]) |sym| {
            if (tag(sym) != .sym or sym == p.heap.kwd.@"&REST" or sym == p.heap.kwd.@"&BODY" or sym == p.heap.kwd.@"&OPTIONAL") return null;
        }
        const id = p.count;
        p.plans[id] = .{
            .fun = fun,
            .env = f.env,
            .exp = f.exp,
            .params = try p.arena.dupe(u32, pars[0..n]),
        };
        p.count += 1;
        return id;
    }
};

// Bounded even if a guest has made the form circular or improper.
fn unpack(h: *Heap, list: u32, out: []u32) !?u8 {
    var cur = list;
    var n: u8 = 0;
    while (cur != nil) : (n += 1) {
        if (n == out.len or tag(cur) != .duo) return null;
        const pair = try h.row(.duo, cur);
        out[n] = pair.car;
        cur = pair.cdr;
    }
    return n;
}

fn jet(comptime name: []const u8) u32 {
    return comptime blk: {
        @setEvalBranchQuota(10000);
        for (Jets.jets, 0..) |j, i| {
            if (std.mem.eql(u8, j.txt, name)) break :blk W.Imm.make(.jet, i).word();
        }
        @compileError("unknown jet " ++ name);
    };
}

// The compiler specializes on actual function cells and source pairs, never
// on global values or captured environments. STEP! and LOAD can run more
// guest code. Browser jets can expose writable columns or reenter Wisp.
pub fn invalidates(op: u32) bool {
    return switch (op) {
        jet("SET-HEAD!"), jet("SET-TAIL!"), jet("SET-CODE!"), jet("SET-SYMBOL-FUNCTION!"), jet("STEP!"), jet("LOAD") => true,
        else => W.browser and W.Imm.from(op).idx >= Jets.core_jet_count,
    };
}

fn primitive(fun: u32, n: u8) ?Op {
    if (fun == jet("LIST")) return .list;
    return switch (n) {
        1 => switch (fun) {
            jet("HEAD") => .head,
            jet("TAIL") => .tail,
            jet("TYPE-OF") => .typeof,
            jet("SYMBOL?") => .symbol,
            else => null,
        },
        2 => switch (fun) {
            jet("+") => .add,
            jet("-") => .sub,
            jet("<") => .lt,
            jet("EQ?") => .eq,
            jet("CONS") => .cons,
            jet("STRING-EQUAL?") => .string_eq,
            else => null,
        },
        else => null,
    };
}

fn tailPosition(path: Path) bool {
    var cur = path;
    while (cur) |r| : (cur = r.parent) {
        if (r.item != .scope) return false;
    }
    return true;
}

fn local(path: Path, name: u32) ?u8 {
    var cur = path;
    while (cur) |r| : (cur = r.parent) {
        if (r.item != .scope) continue;
        const scope = r.item.scope;
        for (scope.names, 0..) |sym, i| {
            if (sym == name) return scope.base + @as(u8, @intCast(i));
        }
    }
    return null;
}

const Compiler = struct {
    p: *Program,
    plan: *Plan,
    depth: u8 = 0,

    fn extend(c: *Compiler, recipe: Recipe) !Path {
        const ptr = try c.p.arena.create(Recipe);
        ptr.* = recipe;
        return ptr;
    }

    fn argument(c: *Compiler, path: Path, fun: u32, base: u8, done: u8, arity: u8, rest: u32) !Path {
        const pending = Pending{ .fun = fun, .base = base, .done = done, .arity = arity, .rest = rest };
        return c.extend(.{ .parent = path, .item = .{ .argument = pending } });
    }

    fn emit(c: *Compiler, inst: Inst, path: Path) !void {
        if (c.plan.code.items.len == max_code) return error.TooLarge;
        try c.plan.code.append(c.p.arena, inst);
        try c.plan.paths.append(c.p.arena, path);
    }

    fn escape(c: *Compiler, form: u32, path: Path) !void {
        try c.emit(.{ .op = .exit, .imm = form, .steps = 0 }, path);
    }

    // dst is reserved below free. Argument slots already filled by an
    // enclosing expression must survive every nested call and every exit.
    fn expression(c: *Compiler, x: u32, dst: u8, free: u8, path: Path, tail: bool) anyerror!void {
        if (c.depth >= 32 or free + max_args >= max_slots) return error.TooLarge;
        c.depth += 1;
        defer c.depth -= 1;
        const h = c.p.heap;
        switch (tag(x)) {
            .int, .sys, .v08, .v32 => try c.emit(.{ .op = .literal, .dst = dst, .imm = x }, null),
            .sym => {
                if (try h.get(.sym, .pkg, x) == h.keywordPackage) {
                    try c.emit(.{ .op = .literal, .dst = dst, .imm = x }, null);
                } else if (local(path, x)) |slot| {
                    try c.emit(.{ .op = .move, .dst = dst, .a = slot }, null);
                } else {
                    try c.emit(.{ .op = .lookup, .dst = dst, .imm = x }, path);
                }
            },
            .duo => {
                const pair = try h.row(.duo, x);
                if (tag(pair.car) != .sym) return c.escape(x, path);
                const fun = try h.get(.sym, .fun, pair.car);
                var args: [max_args]u32 = undefined;
                const n = try unpack(h, pair.cdr, &args) orelse return c.escape(x, path);
                if (fun == jet("IF") and n == 3) {
                    const test_path = try c.extend(.{ .parent = path, .item = .{ .conditional = .{ .yes = args[1], .no = args[2] } } });
                    try c.expression(args[0], dst, free, test_path, false);
                    const branch = c.plan.code.items.len;
                    try c.emit(.{ .op = .branch, .a = dst, .steps = 2 }, null);
                    try c.expression(args[1], dst, free, path, tail);
                    const skip = c.plan.code.items.len;
                    if (!tail) try c.emit(.{ .op = .jump, .steps = 0 }, null);
                    c.plan.code.items[branch].imm = @intCast(c.plan.code.items.len);
                    try c.expression(args[2], dst, free, path, tail);
                    if (!tail) c.plan.code.items[skip].imm = @intCast(c.plan.code.items.len);
                    return;
                } else if (fun == jet("DO")) {
                    return c.sequence(pair.cdr, args[0..n], dst, free, path, tail);
                } else if (fun == jet("LET") and n > 0 and try h.get(.sym, .fun, h.kwd.DO) == jet("DO")) {
                    return c.bind(x, args[0..n], try h.get(.duo, .cdr, pair.cdr), dst, free, path, tail);
                } else if (fun == jet("QUOTE") and n == 1) {
                    try c.emit(.{ .op = .literal, .dst = dst, .imm = args[0] }, null);
                } else if (fun == jet("%SET!") and n == 2 and tag(args[0]) == .duo) {
                    const q = try h.row(.duo, args[0]);
                    var name: [1]u32 = undefined;
                    if (tag(q.car) != .sym or try h.get(.sym, .fun, q.car) != jet("QUOTE") or
                        (try unpack(h, q.cdr, &name) orelse 0) != 1) return c.escape(x, path);
                    const slot = local(path, name[0]) orelse return c.escape(x, path);
                    try c.emit(.{ .op = .literal, .dst = free, .imm = name[0] }, null);
                    const value_path = try c.argument(path, fun, free, 1, 2, nil);
                    try c.expression(args[1], dst, free + 1, value_path, false);
                    try c.emit(.{ .op = .move, .dst = slot, .a = dst, .steps = 3 }, null);
                } else {
                    const target = if (tag(fun) == .fun) try c.p.target(fun, n) else null;
                    const op: Op = if (target != null)
                        (if (tail and tailPosition(path)) .recur else .call)
                    else
                        primitive(fun, n) orelse return c.escape(x, path);
                    var rest = pair.cdr;
                    var arg_path: Path = null;
                    for (args[0..n], 0..) |arg, i| {
                        const done: u8 = @intCast(i);
                        rest = try h.get(.duo, .cdr, rest);
                        arg_path = try c.argument(path, fun, free, done, n, rest);
                        try c.expression(arg, free + done, free + done + 1, arg_path, false);
                    }
                    const call = Inst{ .op = op, .dst = dst, .a = free, .b = n, .imm = target orelse 0, .steps = n + 1 };
                    try c.emit(call, if (target != null) path else arg_path);
                    if (op == .recur) return;
                }
            },
            else => return c.escape(x, path),
        }
        if (tail) try c.emit(.{ .op = .ret, .a = dst, .steps = 0 }, path);
    }

    fn sequence(c: *Compiler, forms: u32, args: []const u32, dst: u8, free: u8, path: Path, tail: bool) !void {
        if (args.len == 0) return c.expression(nil, dst, free, path, tail);
        try c.emit(.{ .op = .charge, .steps = @intCast(@max(2, args.len)) }, null);
        var rest = forms;
        for (args, 0..) |arg, i| {
            rest = try c.p.heap.get(.duo, .cdr, rest);
            // DO keeps a frame for a singleton, but drops it before the
            // final form of a longer sequence (see Step.Ktx.DO).
            const next = if (rest == nil and i > 0) path else try c.extend(.{ .parent = path, .item = .{ .sequence = rest } });
            try c.expression(arg, dst, free, next, tail and rest == nil);
        }
    }

    fn bind(c: *Compiler, form: u32, args: []const u32, body: u32, dst: u8, free: u8, path: Path, tail: bool) !void {
        const h = c.p.heap;
        var bindings: [max_args]u32 = undefined;
        const n = try unpack(h, args[0], &bindings) orelse return c.escape(form, path);
        const names = try c.p.arena.alloc(u32, n);
        for (bindings[0..n], 0..) |*binding, i| {
            var kv: [2]u32 = undefined;
            if ((try unpack(h, binding.*, &kv) orelse 0) != 2 or tag(kv[0]) != .sym) return c.escape(form, path);
            // scanLetAcc installs the bindings in reverse order.
            names[n - 1 - i] = kv[0];
            binding.* = kv[1];
        }
        const scope = Scope{ .names = names, .base = free };
        try c.emit(.{ .op = .charge, .steps = n + 1 }, null);
        var rest = args[0];
        for (bindings[0..n], 0..) |arg, i| {
            rest = try h.get(.duo, .cdr, rest);
            const index: u8 = @intCast(n - 1 - i);
            const init = Init{ .scope = scope, .index = index, .rest = rest, .body = body };
            const before = try c.extend(.{ .parent = path, .item = .{ .initializer = init } });
            try c.expression(arg, free + index, free + n, before, false);
        }
        const inside = if (n == 0) path else try c.extend(.{ .parent = path, .item = .{ .scope = scope } });
        try c.sequence(body, args[1..], dst, free + n, inside, tail);
    }
};

// The control jets take Rest arguments. Unlike ordinary argument frames,
// their DO and LET body spines are fresh lists, independent of later edits.
fn restList(h: *Heap, forms: u32) !u32 {
    var xs: [max_args]u32 = undefined;
    const n = (try unpack(h, forms, &xs)).?;
    return W.list(h, xs[0..n]);
}

fn publish(h: *Heap, run: *W.Row(.run), path: Path, regs: []const u32) !void {
    const r = path orelse return;
    try publish(h, run, r.parent, regs);
    var frame = W.Row(.ktx){ .env = run.env, .hop = run.way, .fun = undefined, .acc = nil, .arg = nil };
    switch (r.item) {
        .scope => |s| {
            var pairs: [max_args * 2]u32 = undefined;
            for (s.names, 0..) |name, i| {
                pairs[2 * i] = name;
                pairs[2 * i + 1] = regs[s.base + i];
            }
            run.env = try h.cons(try h.newv32(pairs[0 .. 2 * s.names.len]), run.env);
            return;
        },
        .argument => |a| {
            frame.fun = a.fun;
            frame.arg = a.rest;
            if (a.done != 0) {
                frame.acc = try h.filledv32(a.arity + 1, nil);
                const slots = try h.v32slice(frame.acc);
                slots[0] = a.done;
                @memcpy(slots[1..][0..a.done], regs[a.base..][0..a.done]);
            }
        },
        .conditional => |branches| {
            frame.fun = h.kwd.IF;
            frame.arg = try h.cons(branches.yes, branches.no);
        },
        .sequence => |rest| {
            frame.fun = h.kwd.DO;
            frame.arg = try restList(h, rest);
        },
        .initializer => |init| {
            frame.fun = h.kwd.LET;
            frame.arg = init.rest;
            var acc = try h.cons(try h.cons(h.kwd.DO, try restList(h, init.body)), nil);
            var i = init.scope.names.len;
            while (i > init.index) {
                i -= 1;
                acc = try h.cons(init.scope.names[i], acc);
                if (i != init.index) acc = try h.cons(regs[init.scope.base + i], acc);
            }
            frame.acc = acc;
        },
    }
    run.way = try h.new(.ktx, frame);
}

const Frame = struct {
    plan: *Plan,
    pc: usize,
    base: usize,

    fn restore(f: Frame, h: *Heap, run: *W.Row(.run), words: []const u32) !void {
        run.env = f.plan.env;
        try publish(h, run, f.plan.paths.items[f.pc], words[f.base..]);
    }
};

// Collection happens at callee entry. The parameters and the slots needed
// to reconstruct each caller are precisely the live register set. Gaps in
// the windows may be uninitialized or contain pointers from an earlier era.
pub const Roots = struct {
    program: *Program,
    plan: *Plan,
    base: usize,
    depth: usize,

    pub fn move(roots: Roots, gc: *Tidy) !void {
        const p = roots.program;
        for (p.plans[0..p.count]) |*plan| plan.live = false;
        try roots.movePlan(gc, roots.plan);
        try moveWords(gc, p.words[roots.base..][0..roots.plan.params.len]);
        for (p.stack[0..roots.depth]) |frame| {
            try roots.movePlan(gc, frame.plan);
            const regs = p.words[frame.base..];
            var path = frame.plan.paths.items[frame.pc];
            while (path) |r| : (path = r.parent) switch (r.item) {
                .scope => |s| try moveWords(gc, regs[s.base..][0..s.names.len]),
                .argument => |a| try moveWords(gc, regs[a.base..][0..a.done]),
                .initializer => |i| try moveWords(gc, regs[i.scope.base..][i.index + 1 .. i.scope.names.len]),
                .conditional, .sequence => {},
            };
        }
    }

    fn moveWords(gc: *Tidy, words: []u32) !void {
        for (words) |*word| try gc.move(word);
    }

    // Follow static calls, including cycles, but don't keep unrelated cached
    // closures alive. Tidy.move is idempotent on shared recipe prefixes.
    fn movePlan(roots: Roots, gc: *Tidy, plan: *Plan) !void {
        if (plan.live) return;
        plan.live = true;
        try gc.move(&plan.fun);
        try gc.move(&plan.env);
        try gc.move(&plan.exp);
        try moveWords(gc, plan.params);
        for (plan.code.items, plan.paths.items) |*inst, path| {
            switch (inst.op) {
                .literal, .lookup, .exit => try gc.move(&inst.imm),
                .call, .recur => try roots.movePlan(gc, &roots.program.plans[inst.imm]),
                else => {},
            }
            var cur = path;
            while (cur) |r| : (cur = r.parent) switch (r.item) {
                .scope => |s| try moveWords(gc, s.names),
                .argument => |*a| {
                    try gc.move(&a.fun);
                    try gc.move(&a.rest);
                },
                .conditional => |*b| {
                    try gc.move(&b.yes);
                    try gc.move(&b.no);
                },
                .sequence => |*rest| try gc.move(rest),
                .initializer => |*i| {
                    try moveWords(gc, i.scope.names);
                    try gc.move(&i.body);
                    try gc.move(&i.rest);
                },
            };
        }
    }
};

fn count(h: *Heap, plan: *const Plan) !void {
    const counter = try h.getptr(.fun, .cnt, plan.fun);
    counter.* += 1;
    Profile.recordCall(.fun);
    Profile.recordCallArity(plan.params.len);
}

fn signed(x: u32) i31 {
    return @bitCast(@as(u31, @intCast(x)));
}

pub const Result = struct { steps: u32, exited: bool };

pub const Cache = struct {
    arena: std.heap.ArenaAllocator,
    program: ?*Program = null,

    pub fn reset(cache: *Cache) void {
        cache.program = null;
        _ = cache.arena.reset(.retain_capacity);
    }

    fn get(cache: *Cache, h: *Heap) !*Program {
        if (cache.program) |p| return p;
        const arena = cache.arena.allocator();
        const p = try arena.create(Program);
        p.* = .{
            .heap = h,
            .arena = arena,
            .words = try arena.alloc(u32, max_words),
            .stack = try arena.alloc(Frame, max_frames),
        };
        cache.program = p;
        return p;
    }
};

fn compile(p: *Program, first: u8) !void {
    // Appending plans here also discovers callees. No code executes until
    // every referenced plan is complete, including mutually recursive ones.
    var id = first;
    while (id < p.count) : (id += 1) {
        const plan = &p.plans[id];
        var c = Compiler{ .p = p, .plan = plan };
        const params = try c.extend(.{ .parent = null, .item = .{ .scope = .{ .names = plan.params, .base = 0 } } });
        const dst: u8 = @intCast(plan.params.len);
        c.expression(plan.exp, dst, dst + 1, params, true) catch |err| switch (err) {
            error.TooLarge => {
                plan.code.clearRetainingCapacity();
                plan.paths.clearRetainingCapacity();
                try c.escape(plan.exp, params);
            },
            else => return err,
        };
    }
}

/// A null return means source should bind the arguments normally. Once the
/// call is counted, every return instead supplies an executable source run.
pub fn enter(cache: *Cache, step: *Step, fun: u32, args: []const u32, progress: u32) !?Result {
    const h = step.heap;
    const run = step.run;
    const p = try cache.get(h);
    const first = p.count;
    const entry = try p.target(fun, args.len) orelse return null;
    if (first != p.count) {
        errdefer cache.reset();
        const start = if (comptime Profile.enabled) std.Io.Clock.awake.now(h.cap).nanoseconds else 0;
        try compile(p, first);
        if (comptime Profile.enabled) {
            Profile.stats.bytecode_compile_ns += @intCast(std.Io.Clock.awake.now(h.cap).nanoseconds - start);
            Profile.stats.bytecode_plans += p.count - first;
            Profile.stats.bytecode_peak_capacity = @max(Profile.stats.bytecode_peak_capacity, cache.arena.queryCapacity());
        }
    }
    var plan = &p.plans[entry];
    if (plan.code.items[0].op == .exit) return null;
    const words = p.words;
    const stack = p.stack;
    @memcpy(words[0..args.len], args);
    var depth: usize = 0;
    try count(h, plan);
    var base: usize = 0;
    var pc: usize = 0;
    var steps = progress;
    // Inactive cache entries are stale after a flip. Active code remains
    // usable until we next return to the source evaluator.
    var collected = false;
    defer if (collected) cache.reset();
    while (true) {
        const inst = plan.code.items[pc];
        pc += 1;
        steps += inst.steps;
        const regs = words[base..];
        const a = inst.a;
        switch (inst.op) {
            .literal => regs[inst.dst] = inst.imm,
            .move => regs[inst.dst] = regs[a],
            .lookup => regs[inst.dst] = try step.lookup(plan.env, inst.imm) orelse break,
            .charge => {},
            .branch => if (regs[a] == nil) {
                pc = inst.imm;
            },
            .jump => pc = inst.imm,
            .eq => regs[inst.dst] = if (regs[a] == regs[a + 1]) W.t else nil,
            .typeof, .symbol, .string_eq => {
                // These pure jets only write the result register. A type
                // error belongs to the source continuation, like overflow.
                switch (inst.op) {
                    .typeof => try Jets.Funs.@"TYPE-OF"(step, regs[a]),
                    .symbol => try Jets.Funs.@"SYMBOL?"(step, regs[a]),
                    .string_eq => {
                        if (tag(regs[a]) != .v08 or tag(regs[a + 1]) != .v08) break;
                        try Jets.Funs.@"STRING-EQUAL?"(step, regs[a], regs[a + 1]);
                    },
                    else => unreachable,
                }
                regs[inst.dst] = run.val;
            },
            .list => regs[inst.dst] = try W.list(h, regs[a..][0..inst.b]),
            .cons => regs[inst.dst] = try h.cons(regs[a], regs[a + 1]),
            .head, .tail => {
                const pair = regs[a];
                if (pair != nil and tag(pair) != .duo) break;
                regs[inst.dst] = if (pair == nil) nil else if (inst.op == .head)
                    try h.get(.duo, .car, pair)
                else
                    try h.get(.duo, .cdr, pair);
            },
            .add, .sub, .lt => {
                if (tag(regs[a]) != .int or tag(regs[a + 1]) != .int) break;
                const x = signed(regs[a]);
                const y = signed(regs[a + 1]);
                if (inst.op == .lt) {
                    regs[inst.dst] = if (x < y) W.t else nil;
                } else {
                    const result = if (inst.op == .add) @addWithOverflow(x, y) else @subWithOverflow(x, y);
                    if (result[1] != 0) break;
                    regs[inst.dst] = @as(u31, @bitCast(result[0]));
                }
            },
            .call, .recur => {
                if (inst.op == .call) {
                    stack[depth] = .{ .plan = plan, .pc = pc - 1, .base = base };
                    depth += 1;
                    base += a;
                } else {
                    std.mem.copyForwards(u32, regs[0..inst.b], regs[a..][0..inst.b]);
                }
                plan = &p.plans[inst.imm];
                try count(h, plan);
                pc = 0;
                if (depth == max_frames or base + max_slots > words.len) break;
                if (steps >= Step.gc_interval) {
                    steps = 0;
                    if (!h.inhibit_gc) {
                        // Don't retain the source caller's last operand or
                        // environment across a long tail-recursive loop.
                        run.env = nil;
                        run.exp = W.nah;
                        run.val = W.nah;
                        try step.collect(.{ .program = p, .plan = plan, .base = base, .depth = depth });
                        collected = true;
                    }
                }
            },
            .ret => {
                const value = regs[a];
                if (depth == 0) {
                    // A singleton DO restores its own environment on return.
                    var path = plan.paths.items[pc - 1];
                    var cur = path;
                    while (cur) |r| : (cur = r.parent) {
                        if (r.item == .sequence) path = r.parent;
                    }
                    run.env = plan.env;
                    try publish(h, run, path, regs);
                    run.exp = W.nah;
                    run.val = value;
                    return .{ .steps = steps, .exited = false };
                }
                depth -= 1;
                const caller = stack[depth];
                plan = caller.plan;
                base = caller.base;
                pc = caller.pc + 1;
                words[base + plan.code.items[caller.pc].dst] = value;
            },
            .exit => break,
        }
    }

    for (stack[0..depth]) |frame| try frame.restore(h, run, words);
    if (pc == 0) {
        // Window full. The callee is already selected and
        // counted, but no part of its body has run.
        run.env = plan.env;
        var params = Recipe{ .parent = null, .item = .{ .scope = .{ .names = plan.params, .base = 0 } } };
        try publish(h, run, &params, words[base..]);
        run.exp = plan.exp;
        run.val = W.nah;
    } else {
        const frame = Frame{ .plan = plan, .pc = pc - 1, .base = base };
        try frame.restore(h, run, words);
        const inst = plan.code.items[pc - 1];
        if (inst.op == .exit or inst.op == .lookup) {
            steps -= inst.steps;
            run.exp = inst.imm;
            run.val = W.nah;
        } else {
            // A primitive check failed. Re-enter *before* consuming the last
            // value, so the jet builds its usual condition without replay.
            run.exp = W.nah;
            run.val = words[base + inst.a + inst.b - 1];
            steps -= 1;
        }
    }
    return .{ .steps = steps, .exited = true };
}
