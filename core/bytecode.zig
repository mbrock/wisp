//! Disposable register code shared by evaluations on one heap.
const std = @import("std");
const W = @import("wisp.zig");
const Step = @import("step.zig");
const Tidy = @import("tidy.zig");
const Jets = @import("jets.zig");
const Continuation = @import("continuation.zig");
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
    assign,
    bind,
    unbind,
    lookup,
    branch,
    jump,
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
    string_length,
    string_search,
    string_slice,
    closure,
    invoke,
    prompt,
    direct_prompt,
    send,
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
    imm: u32 = 0,
};

const Scope = struct { names: []u32, base: u8, boxed: bool = false };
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
    par: u32,
    exp: u32,
    params: []u32,
    required: u8,
    positional: u8,
    boxed: bool = false,
    live: bool = false,
    code: std.ArrayList(Inst) = .empty,
    paths: std.ArrayList(Path) = .empty,

    fn accepts(plan: *const Plan, arity: usize) bool {
        return arity >= plan.required and (arity <= plan.positional or plan.positional < plan.params.len);
    }

    // Keep one register layout for all arities. Normalize before boxing,
    // tracing or publishing a frame, while the raw operands are still live.
    fn normalize(plan: *const Plan, h: *Heap, regs: []u32, args: []const u32) !void {
        const supplied = @min(args.len, plan.positional);
        @memset(regs[supplied..plan.positional], nil);
        if (plan.positional < plan.params.len)
            regs[plan.positional] = try W.list(h, args[supplied..]);
    }
};

const Program = struct {
    heap: *Heap,
    arena: Allocator,
    plans: [max_functions]Plan = undefined,
    count: u8 = 0,
    dynamic_templates: std.StaticBitSet(max_functions) = .empty,
    words: []u32,
    stack: []Frame,

    fn target(p: *Program, fun: u32, arity: usize) !?u8 {
        const f = try p.heap.row(.fun, fun);
        for (p.plans[0..p.count], 0..) |*plan, i| {
            // A template can also serve one static target (often itself
            // in a recursive function). Indirect calls supply their own env.
            if (plan.fun == nil and plan.exp == f.exp and plan.par == f.par) {
                plan.fun = fun;
                plan.env = f.env;
            }
            if (plan.fun == fun) return if (plan.accepts(arity)) @intCast(i) else null;
        }
        return p.add(fun, f, arity);
    }

    // A fresh closure shares its form and parameter list with its siblings,
    // never its environment or call counter. Keep both out of the template.
    fn dynamic(p: *Program, site: *Inst, f: W.Row(.fun), arity: usize) !?*Plan {
        // A call site usually sees the same body with fresh bindings.
        // The index is a hint only, including after a moving collection.
        const cached = &p.plans[site.imm];
        if (cached.exp != f.exp or cached.par != f.par or !cached.accepts(arity)) {
            const first = p.count;
            site.imm = try p.template(f, arity) orelse return null;
            if (first != p.count) try compile(p, first);
        }
        p.dynamic_templates.set(site.imm);
        return &p.plans[site.imm];
    }

    fn template(p: *Program, f: W.Row(.fun), arity: usize) !?u8 {
        for (p.plans[0..p.count], 0..) |*plan, i| {
            if (plan.exp == f.exp and plan.par == f.par) {
                return if (plan.accepts(arity)) @intCast(i) else null;
            }
        }
        return p.add(nil, f, arity);
    }

    fn add(p: *Program, fun: u32, f: W.Row(.fun), arity: usize) !?u8 {
        if (p.count == max_functions) return null;
        var pars: [max_args]u32 = undefined;
        const raw = try unpack(p.heap, f.par, &pars) orelse return null;
        var n: u8 = 0;
        var required: ?u8 = null;
        var rest = false;
        for (pars[0..raw], 0..) |sym, i| {
            if (tag(sym) != .sym) return null;
            if (sym == p.heap.kwd.@"&REST" or sym == p.heap.kwd.@"&BODY") {
                if (i + 2 != raw) return null;
                rest = true;
                continue;
            }
            if (sym == p.heap.kwd.@"&OPTIONAL") {
                if (required != null or rest) return null;
                required = n;
                continue;
            }
            pars[n] = sym;
            n += 1;
        }
        const positional = n - @as(u8, @intFromBool(rest));
        if (arity < (required orelse positional) or (!rest and arity > positional)) return null;
        const id = p.count;
        p.plans[id] = .{
            .fun = fun,
            .env = if (fun == nil) nil else f.env,
            .par = f.par,
            .exp = f.exp,
            .params = try p.arena.dupe(u32, pars[0..n]),
            .required = required orelse positional,
            .positional = positional,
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

fn primitive(fun: u32, n: u8) ?Op {
    if (fun == jet("LIST")) return .list;
    if (fun == jet("STRING-SEARCH") and (n == 2 or n == 3)) return .string_search;
    if (fun == jet("STRING-SLICE") and n == 3) return .string_slice;
    if (fun == jet("CALL") and n != 0) return .invoke;
    if (fun == jet("CALL-WITH-PROMPT") and n == 3) return .prompt;
    if (fun == jet("SEND-WITH-DEFAULT!") and n == 3) return .send;
    return switch (n) {
        1 => switch (fun) {
            jet("HEAD") => .head,
            jet("TAIL") => .tail,
            jet("TYPE-OF") => .typeof,
            jet("SYMBOL?") => .symbol,
            jet("STRING-LENGTH") => .string_length,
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

// ENV and edits to live code can reveal even bindings the body never
// mentions. Share the whole chain of scopes that enclose a closure.
fn capture(path: Path) void {
    var cur = path;
    while (cur) |r| : (cur = r.parent) {
        if (r.item == .scope) r.item.scope.boxed = true;
    }
}

// A later closure can capture a binding assigned earlier. Resolve stores
// once the whole function is known, leaving other writes as plain moves.
fn resolveStore(inst: *Inst, path: Path) void {
    var cur = path;
    while (cur) |r| : (cur = r.parent) {
        if (r.item != .scope) continue;
        const s = r.item.scope;
        if (inst.dst >= s.base) {
            if (s.boxed) {
                inst.imm = 2 * (inst.dst - s.base) + 1;
            } else inst.op = .move;
            return;
        }
        if (s.boxed) inst.b += 1;
    }
    unreachable;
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
        try c.emit(.{ .op = .exit, .imm = form }, path);
    }

    fn anonymous(c: *Compiler, form: u32) !?W.Row(.fun) {
        const h = c.p.heap;
        var xs: [4]u32 = undefined;
        if ((try unpack(h, form, &xs) orelse 0) != 4 or tag(xs[0]) != .sym or
            try h.get(.sym, .fun, xs[0]) != jet("%FN") or xs[1] != nil) return null;
        return .{ .sym = nil, .par = xs[2], .exp = xs[3], .env = nil, .cnt = 0 };
    }

    // The thunk has no observer after entry. The handler can escape only
    // through a published prompt, where restore builds its function object.
    fn directPrompt(c: *Compiler, args: []const u32, rest: u32, dst: u8, free: u8, path: Path) !bool {
        const thunk = try c.anonymous(args[1]) orelse return false;
        const handler = try c.anonymous(args[2]) orelse return false;
        const body = try c.p.template(thunk, 0) orelse return false;
        const catch_id = try c.p.template(handler, 2) orelse return false;
        capture(path);
        const pending = try c.argument(path, jet("CALL-WITH-PROMPT"), free, 0, 3, rest);
        try c.expression(args[0], free, free + 1, pending, false);
        try c.emit(.{ .op = .direct_prompt, .dst = dst, .a = free, .b = catch_id, .imm = body }, path);
        return true;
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
                    try c.emit(.{ .op = .branch, .a = dst }, null);
                    try c.expression(args[1], dst, free, path, tail);
                    const skip = c.plan.code.items.len;
                    if (!tail) try c.emit(.{ .op = .jump }, null);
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
                } else if (fun == jet("FUNCTION") and n == 1 and tag(args[0]) == .sym) {
                    try c.emit(.{ .op = .literal, .dst = dst, .imm = try h.get(.sym, .fun, args[0]) }, null);
                } else if (fun == jet("%FN") and n == 3) {
                    capture(path);
                    for (args[0..3], 0..) |v, i| try c.emit(.{ .op = .literal, .dst = free + @as(u8, @intCast(i)), .imm = v }, null);
                    try c.emit(.{ .op = .closure, .dst = dst, .a = free }, null);
                } else if (fun == jet("%SET!") and n == 2 and tag(args[0]) == .duo) {
                    const q = try h.row(.duo, args[0]);
                    var name: [1]u32 = undefined;
                    if (tag(q.car) != .sym or try h.get(.sym, .fun, q.car) != jet("QUOTE") or
                        (try unpack(h, q.cdr, &name) orelse 0) != 1) return c.escape(x, path);
                    const slot = local(path, name[0]) orelse return c.escape(x, path);
                    try c.emit(.{ .op = .literal, .dst = free, .imm = name[0] }, null);
                    const value_path = try c.argument(path, fun, free, 1, 2, nil);
                    try c.expression(args[1], dst, free + 1, value_path, false);
                    try c.emit(.{ .op = .assign, .dst = slot, .a = dst }, path);
                } else {
                    const target = if (tag(fun) == .fun) try c.p.target(fun, n) else null;
                    const op: Op = if (target != null)
                        (if (tail and tailPosition(path)) .recur else .call)
                    else
                        primitive(fun, n) orelse return c.escape(x, path);
                    if (op == .prompt and try c.directPrompt(args[0..3], try h.get(.duo, .cdr, pair.cdr), dst, free, path)) {
                        if (tail) try c.emit(.{ .op = .ret, .a = dst }, path);
                        return;
                    }
                    // Scalar jets can read locals in place. Calls and LIST
                    // need a contiguous argument window instead.
                    const scalar = switch (op) {
                        .head, .tail, .typeof, .symbol, .add, .sub, .lt, .eq, .cons, .string_eq, .string_length => true,
                        else => false,
                    };
                    var call = Inst{ .op = op, .dst = dst, .a = free, .b = n, .imm = target orelse 0 };
                    var rest = pair.cdr;
                    var arg_path: Path = null;
                    for (args[0..n], 0..) |arg, i| {
                        const done: u8 = @intCast(i);
                        rest = try h.get(.duo, .cdr, rest);
                        arg_path = try c.argument(path, fun, call.a, done, n, rest);
                        // Save the first value before any form that might
                        // change it, as in (+ x (set! x 4)).
                        const direct = if (scalar and tag(arg) == .sym and (rest == nil or tag(args[1]) != .duo) and
                            try h.get(.sym, .pkg, arg) != h.keywordPackage) local(path, arg) else null;
                        if (direct == null) try c.expression(arg, free + done, free + done + 1, arg_path, false);
                        if (scalar) {
                            call.b = direct orelse free + done;
                            if (i == 0) call.a = call.b;
                        }
                    }
                    try c.emit(call, if (target != null) path else arg_path);
                    if (op == .recur) return;
                }
            },
            else => return c.escape(x, path),
        }
        if (tail) try c.emit(.{ .op = .ret, .a = dst }, path);
    }

    fn sequence(c: *Compiler, forms: u32, args: []const u32, dst: u8, free: u8, path: Path, tail: bool) !void {
        if (args.len == 0) return c.expression(nil, dst, free, path, tail);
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
        var rest = args[0];
        for (bindings[0..n], 0..) |arg, i| {
            rest = try h.get(.duo, .cdr, rest);
            const index: u8 = @intCast(n - 1 - i);
            const init = Init{ .scope = scope, .index = index, .rest = rest, .body = body };
            const before = try c.extend(.{ .parent = path, .item = .{ .initializer = init } });
            try c.expression(arg, free + index, free + n, before, false);
        }
        const inside = if (n == 0) path else try c.extend(.{ .parent = path, .item = .{ .scope = scope } });
        const start = c.plan.code.items.len;
        try c.sequence(body, args[1..], dst, free + n, inside, tail);
        if (n == 0 or !inside.?.item.scope.boxed) return;

        // Only the body can capture this LET. Insert its binding after
        // the parallel initializers, leaving register-only LETs untouched.
        if (c.plan.code.items.len == max_code) return error.TooLarge;
        try c.plan.code.insert(c.p.arena, start, .{ .op = .bind });
        try c.plan.paths.insert(c.p.arena, start, inside);
        for (c.plan.code.items[start + 1 ..]) |*inst| {
            if (inst.op == .branch or inst.op == .jump) inst.imm += 1;
        }
        if (!tail) try c.emit(.{ .op = .unbind }, null);
    }
};

// The control jets take Rest arguments. Unlike ordinary argument frames,
// their DO and LET body spines are fresh lists, independent of later edits.
fn restList(h: *Heap, forms: u32) !u32 {
    var xs: [max_args]u32 = undefined;
    const n = (try unpack(h, forms, &xs)).?;
    return W.list(h, xs[0..n]);
}

fn bindScope(h: *Heap, parent: u32, names: []const u32, values: []const u32) !u32 {
    var pairs: [max_args * 2]u32 = undefined;
    for (names, 0..) |name, i| {
        pairs[2 * i] = name;
        pairs[2 * i + 1] = values[i];
    }
    return h.cons(try h.newv32(pairs[0 .. 2 * names.len]), parent);
}

fn publish(h: *Heap, run: *W.Row(.run), path: Path, regs: []const u32) !void {
    const r = path orelse return;
    if (r.item == .scope and r.item.scope.boxed) {
        // Frames outside the scope need its parent. Frames inside it and
        // all sibling closures must retain the very same mutable vector.
        const env = run.env;
        run.env = try h.get(.duo, .cdr, env);
        try publish(h, run, r.parent, regs);
        run.env = env;
        return;
    }
    try publish(h, run, r.parent, regs);
    var frame = W.Row(.ktx){ .env = run.env, .hop = run.way, .fun = undefined, .acc = nil, .arg = nil };
    switch (r.item) {
        .scope => |s| {
            run.env = try bindScope(h, run.env, s.names, regs[s.base..]);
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
    pc: u16,
    base: u16,
    env: u32,
    // Only delimiters link to the enclosing prompt's stack depth. Zero
    // denotes the heap context, so search skips ordinary calls entirely.
    outer: ?u16 = null,

    // A suspended call has consumed its last operand. Only a guard
    // failure in the executing instruction needs the argument recipe.
    fn callerPath(f: Frame) Path {
        const path = f.plan.paths.items[f.pc];
        return switch (f.plan.code.items[f.pc].op) {
            .invoke, .prompt, .send => path.?.parent,
            else => path,
        };
    }

    fn restore(f: Frame, p: *Program, run: *W.Row(.run)) !void {
        const h = p.heap;
        run.env = f.env;
        try publish(h, run, f.callerPath(), p.words[f.base..]);
        if (f.outer != null) {
            const site = f.plan.code.items[f.pc];
            const args = p.words[f.base + site.a ..];
            const handler = if (site.op == .direct_prompt) blk: {
                const plan = &p.plans[site.b];
                break :blk try h.new(.fun, .{ .sym = nil, .par = plan.par, .exp = plan.exp, .env = f.env, .cnt = 0 });
            } else args[2];
            run.meta = try Continuation.boundary(h, run.*, h.kwd.PROMPT, args[0], handler);
            run.way = W.top;
        }
    }
};

const Transfer = struct {
    depth: u16,
    base: u16,
    fun: u32,
    env: u32,
    plan: *Plan,
};

// Until we select a compilable handler, the send is still pending. A miss
// leaves the entire stack intact for the source jet, including heap prompts.
fn send(p: *Program, sender: Frame, depth: usize, prompt_depth: u16) !?Transfer {
    const site = &sender.plan.code.items[sender.pc];
    const args = p.words[sender.base + site.a ..];
    var cursor = prompt_depth;
    var boundaries: u32 = 0;
    while (cursor != 0) : (cursor = p.stack[cursor - 1].outer.?) {
        const frame = p.stack[cursor - 1];
        boundaries += 1;
        const prompt = frame.plan.code.items[frame.pc];
        const pos = frame.base + prompt.a;
        if (p.words[pos] != args[0]) continue;
        var fun = nil;
        var parent = frame.env;
        const next = if (prompt.op == .direct_prompt) &p.plans[prompt.b] else blk: {
            fun = p.words[pos + 2];
            if (tag(fun) != .fun) return null;
            const handler = try p.heap.row(.fun, fun);
            parent = handler.env;
            break :blk try p.dynamic(site, handler, 2) orelse return null;
        };
        Profile.recordContinuationSearch(boundaries, true);
        var k = nil;
        if (!discardsContinuation(next)) {
            var inside = Step.initRun(nil);
            for (p.stack[cursor..depth]) |f| try f.restore(p, &inside);
            try sender.restore(p, &inside);
            k = try Continuation.snapshot(p.heap, Continuation.Context.fromRun(inside));
        }
        // The handler returns outside the delimiter. Reuse the prompt's
        // dead operand slots for the request and continuation.
        p.words[pos] = args[1];
        p.words[pos + 1] = k;
        return .{ .depth = cursor, .base = pos, .fun = fun, .env = parent, .plan = next };
    }
    return null;
}

// Collection happens at callee entry. The parameters and the slots needed
// to reconstruct each caller are precisely the live register set. Gaps in
// the windows may be uninitialized or contain pointers from an earlier era.
pub const Roots = struct {
    program: *Program,
    plan: *Plan,
    base: usize,
    depth: usize,
    env: *u32,

    pub fn move(roots: Roots, gc: *Tidy) !void {
        const p = roots.program;
        for (p.plans[0..p.count]) |*plan| plan.live = false;
        try roots.movePlan(gc, roots.plan);
        try gc.move(roots.env);
        try moveWords(gc, p.words[roots.base..][0..roots.plan.params.len]);
        for (p.stack[0..roots.depth]) |*frame| {
            try roots.movePlan(gc, frame.plan);
            try gc.move(&frame.env);
            const regs = p.words[frame.base..];
            if (frame.outer != null) {
                const site = frame.plan.code.items[frame.pc];
                try gc.move(&regs[site.a]);
                if (site.op == .prompt) try gc.move(&regs[site.a + 2]);
            }
            var path = frame.callerPath();
            while (path) |r| : (path = r.parent) switch (r.item) {
                .scope => |s| try moveWords(gc, regs[s.base..][0..s.names.len]),
                .argument => |a| try moveWords(gc, regs[a.base..][0..a.done]),
                .initializer => |i| try moveWords(gc, regs[i.scope.base..][i.index + 1 .. i.scope.names.len]),
                .conditional, .sequence => {},
            };
        }
        // A loop can revisit a dynamic call after every collection. Trace
        // templates used by this VM entry, never a history of past requests.
        var used = p.dynamic_templates.iterator(.{});
        while (used.next()) |i| try roots.movePlan(gc, &p.plans[i]);
        // Erase inactive keys before the heap can reuse a dead index.
        for (p.plans[0..p.count]) |*plan| {
            if (!plan.live) {
                plan.fun = W.zap;
                plan.par = W.zap;
            }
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
        try gc.move(&plan.par);
        try gc.move(&plan.exp);
        try moveWords(gc, plan.params);
        for (plan.code.items, plan.paths.items) |*inst, path| {
            switch (inst.op) {
                .literal, .lookup, .exit => try gc.move(&inst.imm),
                .call, .recur => try roots.movePlan(gc, &roots.program.plans[inst.imm]),
                .direct_prompt => {
                    try roots.movePlan(gc, &roots.program.plans[inst.imm]);
                    try roots.movePlan(gc, &roots.program.plans[inst.b]);
                },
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

fn count(h: *Heap, fun: u32, arity: usize) !void {
    if (fun != nil) {
        const counter = try h.getptr(.fun, .cnt, fun);
        counter.* += 1;
    }
    Profile.recordCall(.fun);
    Profile.recordCallArity(arity);
}

fn signed(x: u32) i31 {
    return @bitCast(@as(u31, @intCast(x)));
}

pub const Result = struct { exited: bool };

pub const Cache = struct {
    arena: std.heap.ArenaAllocator,
    program: ?*Program = null,

    pub fn reset(cache: *Cache) void {
        cache.program = null;
        _ = cache.arena.reset(.{ .retain_with_limit = 512 * 1024 });
    }

    fn get(cache: *Cache, h: *Heap) !*Program {
        if (cache.program) |p| {
            p.heap = h; // Heap can be moved by value between evaluations.
            return p;
        }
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
    const start = if (comptime Profile.enabled) std.Io.Clock.awake.now(p.heap.cap).nanoseconds else 0;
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
        plan.boxed = params.?.item.scope.boxed;
        for (plan.code.items, plan.paths.items) |*inst, path| {
            if (inst.op == .assign) resolveStore(inst, path);
        }
    }
    if (comptime Profile.enabled) {
        Profile.stats.bytecode_compile_ns += @intCast(std.Io.Clock.awake.now(p.heap.cap).nanoseconds - start);
        Profile.stats.bytecode_plans += p.count - first;
    }
}

// The handler can observe the continuation through ENV, another capture or
// an escaping closure even without naming it. Only elide a snapshot for a
// complete, straight-line return of a constant or the request itself.
fn discardsContinuation(plan: *const Plan) bool {
    const code = plan.code.items;
    if (code.len != 2 or code[1].op != .ret) return false;
    return code[0].op == .literal or (code[0].op == .move and code[0].a == 0 and plan.positional != 0);
}

/// A null return means source should bind the arguments normally. Once the
/// call is counted, every return instead supplies an executable source run.
pub fn enter(cache: *Cache, step: *Step, fun: u32, args: []const u32) !?Result {
    const h = step.heap;
    const run = step.run;
    errdefer cache.reset();
    defer if (comptime Profile.enabled) {
        Profile.stats.bytecode_peak_capacity = @max(Profile.stats.bytecode_peak_capacity, cache.arena.queryCapacity());
    };
    const f = try h.row(.fun, fun);
    var p = try cache.get(h);
    // Only evict between VM entries, never under a suspended caller. Keep
    // serving hits even if a large call graph used the very last slot.
    var first = p.count;
    const entry = try p.template(f, args.len) orelse retry: {
        if (first != max_functions) return null;
        cache.reset();
        p = try cache.get(h);
        first = 0;
        break :retry try p.template(f, args.len) orelse return null;
    };
    if (first != p.count) try compile(p, first);
    var plan = &p.plans[entry];
    if (plan.code.items[0].op == .exit) return null;
    p.dynamic_templates = .empty;
    const words = p.words;
    const stack = p.stack;
    const supplied = @min(args.len, plan.positional);
    @memcpy(words[0..supplied], args[0..supplied]);
    try plan.normalize(h, words, args);
    var depth: usize = 0;
    var prompt_depth: u16 = 0;
    try count(h, fun, args.len);
    var env = if (plan.boxed) try bindScope(h, f.env, plan.params, words) else f.env;
    var base: usize = 0;
    var pc: usize = 0;
    // Inactive cache entries are stale after a flip. Active code remains
    // usable until we next return to the source evaluator.
    var collected = false;
    defer if (collected) cache.reset();
    while (true) {
        const inst = plan.code.items[pc];
        pc += 1;
        const regs = words[base..];
        const a = inst.a;
        switch (inst.op) {
            .literal => regs[inst.dst] = inst.imm,
            .move => regs[inst.dst] = regs[a],
            .assign => {
                regs[inst.dst] = regs[a];
                var store = env;
                for (0..inst.b) |_| store = try h.get(.duo, .cdr, store);
                const slots = try h.v32slice(try h.get(.duo, .car, store));
                slots[inst.imm] = regs[a];
            },
            .bind => {
                const scope = plan.paths.items[pc - 1].?.item.scope;
                env = try bindScope(h, env, scope.names, regs[scope.base..]);
            },
            .unbind => env = try h.get(.duo, .cdr, env),
            .closure => regs[inst.dst] = try h.new(.fun, .{
                .sym = regs[a],
                .par = regs[a + 1],
                .exp = regs[a + 2],
                .env = env,
                .cnt = 0,
            }),
            .lookup => regs[inst.dst] = try step.lookup(env, inst.imm) orelse break,
            .branch => if (regs[a] == nil) {
                pc = inst.imm;
            },
            .jump => pc = inst.imm,
            .eq => regs[inst.dst] = if (regs[a] == regs[inst.b]) W.t else nil,
            .typeof, .symbol, .string_eq, .string_length, .string_search, .string_slice => {
                // Guard before allocating. Type and bounds errors belong
                // to the pending source call, just like overflow.
                switch (inst.op) {
                    .typeof => try Jets.Funs.@"TYPE-OF"(step, regs[a]),
                    .symbol => try Jets.Funs.@"SYMBOL?"(step, regs[a]),
                    .string_eq => {
                        if (tag(regs[a]) != .v08 or tag(regs[inst.b]) != .v08) break;
                        try Jets.Funs.@"STRING-EQUAL?"(step, regs[a], regs[inst.b]);
                    },
                    .string_length => {
                        if (tag(regs[a]) != .v08) break;
                        try Jets.Funs.@"STRING-LENGTH"(step, regs[a]);
                    },
                    .string_search => {
                        const operands = regs[a..][0..inst.b];
                        if (tag(operands[0]) != .v08 or tag(operands[1]) != .v08) break;
                        if (operands.len == 3 and operands[2] > try h.get(.v08, .len, operands[0])) break;
                        try Jets.Funs.@"STRING-SEARCH"(step, operands[0], operands[1], operands[2..]);
                    },
                    .string_slice => {
                        const start = regs[a + 1];
                        const end = regs[a + 2];
                        if (tag(regs[a]) != .v08 or start > end or end > try h.get(.v08, .len, regs[a])) break;
                        try Jets.Funs.@"STRING-SLICE"(step, regs[a], start, end);
                    },
                    else => unreachable,
                }
                regs[inst.dst] = run.val;
            },
            .list => regs[inst.dst] = try W.list(h, regs[a..][0..inst.b]),
            .cons => regs[inst.dst] = try h.cons(regs[a], regs[inst.b]),
            .head, .tail => {
                const pair = regs[a];
                if (pair != nil and tag(pair) != .duo) break;
                regs[inst.dst] = if (pair == nil) nil else if (inst.op == .head)
                    try h.get(.duo, .car, pair)
                else
                    try h.get(.duo, .cdr, pair);
            },
            .add, .sub, .lt => {
                if (tag(regs[a]) != .int or tag(regs[inst.b]) != .int) break;
                const x = signed(regs[a]);
                const y = signed(regs[inst.b]);
                if (inst.op == .lt) {
                    regs[inst.dst] = if (x < y) W.t else nil;
                } else {
                    const result = if (inst.op == .add) @addWithOverflow(x, y) else @subWithOverflow(x, y);
                    if (result[1] != 0) break;
                    regs[inst.dst] = @as(u31, @bitCast(result[0]));
                }
            },
            .call, .recur, .invoke, .prompt, .direct_prompt, .send => {
                const caller = Frame{ .plan = plan, .pc = @intCast(pc - 1), .base = @intCast(base), .env = env };
                var callee: u32 = undefined;
                var arity = inst.b;
                if (inst.op == .send) {
                    arity = 2;
                    const transfer = try send(p, caller, depth, prompt_depth) orelse break;
                    depth = transfer.depth;
                    prompt_depth = stack[depth - 1].outer.?;
                    stack[depth - 1].outer = null;
                    base = transfer.base;
                    callee = transfer.fun;
                    plan = transfer.plan;
                    env = transfer.env;
                } else {
                    var offset = a;
                    var next: *Plan = undefined;
                    var parent: u32 = undefined;
                    if (inst.op == .direct_prompt) {
                        arity = 0;
                        callee = nil;
                        next = &p.plans[inst.imm];
                        parent = env;
                        offset += 1;
                    } else if (inst.op == .invoke or inst.op == .prompt) {
                        const prompt = inst.op == .prompt;
                        callee = regs[a + @as(u8, @intFromBool(prompt))];
                        if (tag(callee) != .fun) break;
                        const closure = try h.row(.fun, callee);
                        arity = if (prompt) 0 else inst.b - 1;
                        next = try p.dynamic(&plan.code.items[pc - 1], closure, arity) orelse break;
                        parent = closure.env;
                        // Keep the tag and handler live beneath the thunk.
                        offset += if (prompt) @as(u8, 3) else 1;
                    } else {
                        next = &p.plans[inst.imm];
                        callee = next.fun;
                        parent = next.env;
                    }
                    if (inst.op == .recur) {
                        std.mem.copyForwards(u32, regs[0..inst.b], regs[a..][0..inst.b]);
                    } else {
                        stack[depth] = caller;
                        depth += 1;
                        if (inst.op == .prompt or inst.op == .direct_prompt) {
                            stack[depth - 1].outer = prompt_depth;
                            prompt_depth = @intCast(depth);
                        }
                        base += offset;
                    }
                    plan = next;
                    env = parent;
                }
                if (plan.required != plan.params.len)
                    try plan.normalize(h, words[base..], words[base..][0..arity]);
                try count(h, callee, arity);
                if (plan.boxed) env = try bindScope(h, env, plan.params, words[base..]);
                pc = 0;
                // The next callee may need slots beyond its supplied operands
                // for omitted optionals before we can exit to source here.
                if (depth == max_frames or base + max_slots + max_args > words.len) break;
                if (h.service) |service| {
                    try service.check();
                    if (service.shouldYield()) break;
                }
                if (h.needsCollection()) {
                    // Don't retain the source caller's last operand or
                    // environment across a long tail-recursive loop.
                    run.env = nil;
                    run.exp = W.nah;
                    run.val = W.nah;
                    try step.collect(.{ .program = p, .plan = plan, .base = base, .depth = depth, .env = &env });
                    collected = true;
                }
            },
            .ret => {
                const value = regs[a];
                if (depth == 0) {
                    // A singleton DO restores its own environment on return.
                    var path = plan.paths.items[pc - 1];
                    var cur = path;
                    run.env = env;
                    while (cur) |r| : (cur = r.parent) {
                        if (r.item == .scope and r.item.scope.boxed) env = try h.get(.duo, .cdr, env);
                        if (r.item == .sequence) {
                            path = r.parent;
                            run.env = env;
                        }
                    }
                    try publish(h, run, path, regs);
                    run.exp = W.nah;
                    run.val = value;
                    return .{ .exited = false };
                }
                depth -= 1;
                const caller = stack[depth];
                if (caller.outer) |outer| prompt_depth = outer;
                plan = caller.plan;
                env = caller.env;
                base = caller.base;
                pc = caller.pc + 1;
                words[base + plan.code.items[caller.pc].dst] = value;
            },
            .exit => break,
        }
    }

    for (stack[0..depth]) |frame| try frame.restore(p, run);
    if (pc == 0) {
        // Full window or scheduler yield. The callee is already selected
        // and counted, but no part of its body has run.
        run.env = if (plan.boxed) env else try bindScope(h, env, plan.params, words[base..]);
        run.exp = plan.exp;
        run.val = W.nah;
    } else {
        run.env = env;
        try publish(h, run, plan.paths.items[pc - 1], words[base..]);
        const inst = plan.code.items[pc - 1];
        if (inst.op == .exit or inst.op == .lookup) {
            run.exp = inst.imm;
            run.val = W.nah;
        } else {
            // A primitive check failed. Re-enter *before* consuming the last
            // value, so the jet builds its usual condition without replay.
            run.exp = W.nah;
            const last = switch (inst.op) {
                .invoke, .prompt, .send, .string_search, .string_slice => inst.a + inst.b - 1,
                else => inst.b,
            };
            run.val = words[base + last];
        }
    }
    return .{ .exited = true };
}
