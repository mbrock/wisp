// -*- fill-column: 64; -*-
//
// This file is part of Wisp.
//
// Wisp is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License
// as published by the Free Software Foundation, either version
// 3 of the License, or (at your option) any later version.
//
// Wisp is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General
// Public License along with Wisp. If not, see
// <https://www.gnu.org/licenses/>.
//

const std = @import("std");

const Wisp = @import("./wisp.zig");
const Tidy = @import("./tidy.zig");
const Sexp = @import("./sexp.zig");
const Jets = @import("./jets.zig");
const Tape = @import("./tape.zig");
const Profile = @import("./profile.zig");
const Continuation = @import("./continuation.zig");
const Bytecode = @import("bytecode.zig");
const compiled = Heap.compiled;

const Step = @This();
const Heap = Wisp.Heap;

pub const Run = Wisp.Row(.run);

const Status = enum { val, exp };

heap: *Heap,
run: *Run,
tmp: std.mem.Allocator,
allow_bytecode: bool = false,

fn enterCompiled(step: *Step, fun: u32, args: []const u32) !bool {
    if (!step.allow_bytecode or wtf) return false;
    const h = step.heap;
    // Lend the arena to the VM. A collection may replace the entire heap
    // while its registers are live. Host calls always return to source first.
    const cache = h.code orelse blk: {
        const fresh = try h.orb.create(Bytecode.Cache);
        fresh.* = .{ .arena = std.heap.ArenaAllocator.init(h.orb) };
        break :blk fresh;
    };
    h.code = null;
    defer h.code = cache;
    const result = try Bytecode.enter(cache, step, fun, args) orelse return false;
    if (comptime Profile.enabled) {
        Profile.stats.bytecode_entries += 1;
        Profile.stats.bytecode_exits += @intFromBool(result.exited);
    }
    return true;
}

pub var wtf = false;

pub fn initRun(exp: u32) Run {
    return .{
        .way = top,
        .meta = top,
        .env = nil,
        .err = nil,
        .val = nah,
        .exp = exp,
    };
}

const assert = std.debug.assert;
const expectEqual = std.testing.expectEqual;
const expectEqualStrings = std.testing.expectEqualStrings;

const Oof = Wisp.Oof;
const Ptr = Wisp.Ptr;
const Row = Wisp.Row;
const nah = Wisp.nah;
const nil = Wisp.nil;
const ref = Wisp.ref;
const t = Wisp.t;
const tagOf = Wisp.tagOf;
const top = Wisp.top;

pub fn once(heap: *Heap, run: *Run) !void {
    var buf: [4096]u8 = undefined;
    var tmp = std.heap.BufferFirstAllocator.init(&buf, heap.orb);
    var step = Step{
        .heap = heap,
        .run = run,
        .tmp = tmp.allocator(),
    };
    step.attemptOneStep() catch |e| try step.handleError(e);
}

fn makeCondition(step: *Step, err: anyerror) !u32 {
    return if (step.run.err == nil)
        try step.heap.newv32(&.{
            step.heap.kwd.@"LOW-LEVEL-ERROR",
            try step.heap.newv08(@errorName(err)),
        })
    else
        step.run.err;
}

pub fn handleError(step: *Step, err: anyerror) !void {
    // The JS callback wrapper owns the original exception. Unwind normally
    // through Zig so the web jet guard, temporary roots and cache are freed.
    if (Wisp.browser and err == error.HostException) return err;
    // The service owner is ending this turn. Lisp must not catch that.
    if (err == error.Interrupted or err == error.HeapLimit) return err;
    const condition = try step.makeCondition(err);
    step.run.err = nil;
    try Jets.Funs.@"SEND-WITH-DEFAULT!"(step, step.heap.kwd.ERROR, condition, Wisp.nah);
}

pub fn attemptOneStep(step: *Step) !void {
    const heap = step.heap;
    const run = step.run;
    const exp = run.exp;
    const val = run.val;

    if (wtf) {
        std.log.warn("\n", .{});
        try Sexp.warn("env", heap, run.env);
        try Sexp.warn("ktx", heap, run.way);
    }

    if (val == nah) {
        if (wtf) try Sexp.warn("exp", heap, exp);
        switch (tagOf(exp)) {
            .int, .v08, .v32, .sys => step.give(.val, exp),
            .sym => return step.findVariable(exp),
            .duo => return step.intoPair(exp),
            else => return error.UnknownExpressionTag,
        }
    } else {
        if (wtf) try Sexp.warn("val", heap, val);
        return step.proceed(val);
    }
}

fn findVariable(step: *Step, sym: u32) !void {
    const pkg = try step.heap.get(.sym, .pkg, sym);
    if (pkg == step.heap.keywordPackage) return step.give(.val, sym);
    const value = try step.lookup(step.run.env, sym) orelse
        return step.fail(&.{ step.heap.kwd.@"UNBOUND-VARIABLE", sym });
    step.give(.val, value);
}

pub fn lookup(step: *Step, env: u32, sym: u32) !?u32 {
    // Explicit lexical binders remain lexical, even when the
    // symbol is declared dynamic or dynamically bound later.
    var frames: u32 = 0;
    var comparisons: u32 = 0;
    var cur = env;
    while (cur != nil) {
        if (comptime Profile.enabled) frames += 1;
        const curduo = try step.heap.row(.duo, cur);
        const v32 = try step.heap.v32view(curduo.car);
        var i: usize = 0;
        while (i < v32.len) : (i += 2) {
            if (comptime Profile.enabled) comparisons += 1;
            if (v32[i] == sym) {
                Profile.recordLexicalLookup(
                    frames,
                    comparisons,
                    false,
                );
                return v32[i + 1];
            }
        }
        cur = curduo.cdr;
    }

    if ((try step.heap.get(.sym, .dyn, sym)) != nil) {
        if (try step.findDynamicBinding(sym)) |ktx| {
            Profile.recordLexicalLookup(frames, comparisons, false);
            return try Continuation.value(step.heap, ktx);
        }
    }

    Profile.recordLexicalLookup(frames, comparisons, true);
    const value = try step.heap.get(.sym, .val, sym);
    return if (value == nah) null else value;
}

pub fn findDynamicBinding(step: *Step, name: u32) !?u32 {
    return Continuation.findBinding(step.heap, step.run.meta, name);
}

pub fn fail(step: *Step, xs: []const u32) !void {
    step.run.err = try step.heap.newv32(xs);
    return Oof.Err;
}

fn intoPair(step: *Step, p: u32) !void {
    const duo = try step.heap.row(.duo, p);
    const car = duo.car;
    const kwd = step.heap.kwd;

    if (tagOf(car) != .sym) {
        return step.fail(&.{
            kwd.@"INVALID-CALLEE",
            car,
        });
    }

    switch (try step.heap.get(.sym, .fun, car)) {
        nil => return fail(step, &[_]u32{
            kwd.@"UNDEFINED-FUNCTION",
            car,
        }),
        else => |fun| try intoCall(step, fun, duo.cdr),
    }
}

fn intoCall(step: *Step, fun: u32, arg: u32) !void {
    return switch (tagOf(fun)) {
        .jet => intoJet(step, fun, arg),
        .fun => intoFunction(step, fun, arg),
        .mac => intoMacro(step, fun, arg),
        else => error.BadCallTag,
    };
}

fn intoJet(step: *Step, fun: u32, arg: u32) !void {
    const idx = Wisp.Imm.from(fun).idx;
    const jet = Jets.jets[idx];

    switch (jet.ilk) {
        .fun => {
            if (arg == nil) {
                try step.oper(fun, nil, false);
            } else {
                try step.iter(fun, arg);
            }
        },

        .ctl => {
            try oper(step, fun, arg, false);
        },
    }
}

fn iter(step: *Step, fun: u32, arg: u32) !void {
    // Argument vectors stay writable until capture freezes their
    // frame. A resumed frame gets a private vector on first write.
    const duo = try step.heap.row(.duo, arg);
    step.give(.exp, duo.car);
    step.run.way = try step.heap.new(.ktx, .{
        .hop = step.run.way,
        .env = step.run.env,
        .fun = fun,
        .acc = nil,
        .arg = duo.cdr,
    });
}

fn intoFunction(step: *Step, fun: u32, arg: u32) !void {
    if (arg == nil) {
        try step.call(fun, nil, false);
    } else {
        try step.iter(fun, arg);
    }
}

fn intoMacro(step: *Step, fun: u32, arg: u32) !void {
    const way = try step.heap.new(.ktx, .{
        .hop = step.run.way,
        .env = step.run.env,
        .fun = step.heap.kwd.EVAL,
        .acc = nil,
        .arg = nil,
    });

    try step.call(fun, arg, false);

    step.run.way = way;
}

pub fn proceed(step: *Step, x: u32) !void {
    if (step.run.way == top) {
        if (step.run.meta == top) {
            step.run.env = nil;
            step.give(.val, x);
        } else {
            const entry = try step.heap.row(.ktx, step.run.meta);
            (try Continuation.outer(step.heap, entry)).install(step.run);
            step.run.env = entry.env;
        }
        return;
    }

    switch (tagOf(step.run.way)) {
        .ktx => try step.execKtx(try step.heap.row(.ktx, step.run.way)),

        else => |tag| {
            std.log.err(
                "cannot proceed with continuation {any}",
                .{tag},
            );

            return error.BadContinuationTag;
        },
    }
}

fn scanValues(
    step: *Step,
    fun: u32,
    exp: u32,
    par: u32,
    vals: []const u32,
) !void {
    var pars = try step.scanListAlloc(par);
    defer pars.deinit(step.tmp);

    Profile.recordCallArity(vals.len);
    var scope = try step.tmp.alloc(u32, 2 * pars.items.len);
    defer step.tmp.free(scope);

    var i: usize = 0; // how many pars we scanned
    var n: usize = 0; // how many vars we bound
    var m: usize = 0; // how many vals we used

    var optional: bool = false;

    loop: while (i < pars.items.len) : (i += 1) {
        const x = pars.items[i];
        if (x == step.heap.kwd.@"&REST" or x == step.heap.kwd.@"&BODY") {
            scope[n * 2 + 0] = pars.items[i + 1];
            scope[n * 2 + 1] = try Wisp.list(
                step.heap,
                vals[m..vals.len],
            );

            n += 1;
            m = vals.len;

            break :loop;
        } else if (x == step.heap.kwd.@"&OPTIONAL") {
            optional = true;
        } else if (m < vals.len) {
            scope[n * 2 + 0] = x;
            scope[n * 2 + 1] = vals[m];
            n += 1;
            m += 1;
        } else if (optional) {
            scope[n * 2 + 0] = x;
            scope[n * 2 + 1] = nil;
            n += 1;
        } else {
            try step.fail(&[_]u32{
                step.heap.kwd.@"PROGRAM-ERROR",
                step.heap.kwd.@"INVALID-ARGUMENT-COUNT",
                @intCast(vals.len),
                fun,
            });
        }
    }

    if (m < vals.len) {
        try step.fail(&[_]u32{
            step.heap.kwd.@"PROGRAM-ERROR",
            step.heap.kwd.@"INVALID-ARGUMENT-COUNT",
            @intCast(vals.len),
            fun,
        });
    }

    step.run.env = try step.heap.cons(
        try step.heap.newv32(scope[0 .. n * 2]),
        step.run.env,
    );

    step.give(.exp, exp);
}

fn symname(step: *Step, sym: u32) ![]const u8 {
    if (tagOf(sym) == .sym) {
        return try step.heap.v08slice(try step.heap.get(.sym, .str, sym));
    } else {
        return "anonymous";
    }
}

/// Perform an application, either by directly calling a builtin
/// or by entering a closure.
pub fn call(
    step: *Step,
    funptr: u32,
    args: u32,
    rev: bool,
) anyerror!void {
    if (wtf) {
        try step.warn("call", funptr);
    }

    switch (tagOf(funptr)) {
        .jet => {
            try step.oper(funptr, args, rev);
        },

        .fun, .mac => {
            var vals: std.ArrayList(u32) = if (args == nil) .empty else try step.scanListAlloc(args);
            defer vals.deinit(step.tmp);
            if (rev) {
                Profile.recordListReverse(vals.items.len);
                std.mem.reverse(u32, vals.items);
            }
            if (tagOf(funptr) == .fun) return step.callValues(funptr, vals.items);

            Profile.recordCall(.mac);
            const mac = try step.heap.row(.mac, funptr);
            step.run.env = mac.env;
            try step.scanValues(funptr, mac.exp, mac.par, vals.items);
            try step.heap.set(.mac, .cnt, funptr, 1 + mac.cnt);
        },

        .ktx => {
            Profile.recordCall(.continuation);
            var vals = try step.scanListAlloc(args);
            defer vals.deinit(step.tmp);

            if (vals.items.len != 1) {
                try step.fail(&[_]u32{
                    step.heap.kwd.@"PROGRAM-ERROR",
                    step.heap.kwd.@"CONTINUATION-CALL-ERROR",
                });
            } else {
                (try step.composeContinuation(funptr)).install(step.run);
                step.give(.val, vals.items[0]);
                try step.proceed(vals.items[0]);
            }
        },

        .sys => {
            if (funptr == top) {
                Profile.recordCall(.continuation);
                var vals = try step.scanListAlloc(args);
                defer vals.deinit(step.tmp);

                if (vals.items.len != 1) {
                    try step.fail(&.{
                        step.heap.kwd.@"PROGRAM-ERROR",
                        step.heap.kwd.@"CONTINUATION-CALL-ERROR",
                    });
                } else {
                    (try step.composeContinuation(funptr)).install(step.run);
                    step.give(.val, vals.items[0]);
                    try step.proceed(vals.items[0]);
                }
            } else {
                try step.fail(&.{
                    step.heap.kwd.@"PROGRAM-ERROR",
                    step.heap.kwd.@"CONTINUATION-CALL-ERROR",
                    funptr,
                });
            }
        },

        else => {
            try Sexp.warn("oof", step.heap, funptr);
            return error.BadFunctionTag;
        },
    }
}

fn callValues(step: *Step, funptr: u32, args: []u32) !void {
    switch (tagOf(funptr)) {
        .jet => try step.operValues(funptr, args),

        .fun => {
            if (compiled and try step.enterCompiled(funptr, args)) return;
            Profile.recordCall(.fun);
            const fun = try step.heap.row(.fun, funptr);
            step.run.env = fun.env;
            try step.scanValues(funptr, fun.exp, fun.par, args);
            try step.heap.set(.fun, .cnt, funptr, 1 + fun.cnt);
        },

        else => return error.BadFunctionTag,
    }
}

pub fn warn(step: *Step, text: []const u8, exp: u32) !void {
    try Sexp.warn(text, step.heap, exp);
}

pub fn composeContinuation(step: *Step, way: u32) !Continuation.Context {
    return Continuation.compose(step.heap, try Continuation.context(step.heap, way), step.run.*);
}

pub fn debug(heap: *Heap, txt: []const u8, val: u32) !void {
    try Sexp.warn(txt, heap, val);
}

fn writableFrame(step: *Step, frame: Row(.ktx)) !Row(.ktx) {
    if (ref(step.run.way) >= step.heap.frozen_ktx) return frame;
    step.run.way = try step.heap.copyContinuationFrame(step.run.way);
    return step.heap.row(.ktx, step.run.way);
}

const Ktx = struct {
    fn funargs(step: *Step, original: Row(.ktx)) !void {
        Profile.recordArgument();
        // The last operand consumes the frame. A frozen prefix must stay
        // reusable, but neither a heap copy nor a new frame will escape.
        if (original.arg == nil and original.acc != nil and ref(step.run.way) < step.heap.frozen_ktx) {
            const acc = try step.heap.v32view(original.acc);
            const pos = acc[0];
            if (pos + 1 >= acc.len) return error.BadContinuationArgumentIndex;
            const args = try step.tmp.dupe(u32, acc[1..]);
            defer step.tmp.free(args);
            args[pos] = step.run.val;
            step.run.env = original.env;
            step.run.way = original.hop;
            return step.callValues(original.fun, args);
        }
        const ktx = if (original.acc == nil and original.arg == nil)
            original
        else
            try step.writableFrame(original);

        // Come back to the environment of the call form.
        step.run.env = ktx.env;

        if (ktx.acc == nil and ktx.arg == nil) {
            var value = [1]u32{step.run.val};
            step.run.way = ktx.hop;
            try step.callValues(ktx.fun, &value);
        } else if (ktx.acc == nil) {
            const vector = try step.heap.filledv32(
                2 + try Wisp.length(step.heap, ktx.arg),
                nil,
            );
            var acc = try step.heap.v32slice(vector);
            acc[0] = 1;
            acc[1] = step.run.val;
            const argduo = try step.heap.row(.duo, ktx.arg);
            try step.heap.set(.ktx, .acc, step.run.way, vector);
            try step.heap.set(.ktx, .arg, step.run.way, argduo.cdr);
            step.give(.exp, argduo.car);
        } else {
            var acc = try step.heap.v32slice(ktx.acc);
            const pos = acc[0];
            if (pos + 1 >= acc.len)
                return error.BadContinuationArgumentIndex;
            acc[pos + 1] = step.run.val;
            acc[0] = pos + 1;
            if (ktx.arg == nil) {
                step.run.way = ktx.hop;
                try step.callValues(ktx.fun, acc[1..]);
            } else {
                const argduo = try step.heap.row(.duo, ktx.arg);
                try step.heap.set(.ktx, .arg, step.run.way, argduo.cdr);
                step.give(.exp, argduo.car);
            }
        }
    }

    fn EVAL(step: *Step, ktx: Row(.ktx)) !void {
        const exp = step.run.val;
        step.run.* = .{
            .err = nil,
            .env = ktx.env,
            .way = ktx.hop,
            .meta = step.run.meta,
            .exp = exp,
            .val = nah,
        };
    }

    fn DO(step: *Step, ktx: Row(.ktx)) !void {
        if (ktx.arg == nil) {
            step.run.way = ktx.hop;
            step.run.env = ktx.env;
        } else {
            const argduo = try step.heap.row(.duo, ktx.arg);

            step.give(.exp, argduo.car);
            step.run.env = ktx.env;

            if (argduo.cdr == nil) {
                step.run.way = ktx.hop;
            } else {
                _ = try step.writableFrame(ktx);
                try step.heap.set(.ktx, .arg, step.run.way, argduo.cdr);
            }
        }
    }

    fn LET(step: *Step, ktx: Row(.ktx)) !void {
        // LET (k v1 k1 ... x) ((k e) ...)
        const val = step.run.val;

        if (ktx.arg == nil) {
            var exp: u32 = undefined;

            const env = try scanLetAcc(
                step.heap,
                ktx.env,
                val,
                ktx.acc,
                &exp,
            );

            step.run.way = ktx.hop;
            step.run.env = env;
            step.give(.exp, exp);
        } else {
            const valacc = try step.heap.cons(val, ktx.acc);
            const argduo = try step.heap.row(.duo, ktx.arg);
            const letduo = try step.heap.row(.duo, argduo.car);
            const letsym = letduo.car;
            const letexp = try step.heap.get(.duo, .car, letduo.cdr);
            const symacc = try step.heap.cons(letsym, valacc);

            _ = try step.writableFrame(ktx);
            try step.heap.set(.ktx, .acc, step.run.way, symacc);
            try step.heap.set(.ktx, .arg, step.run.way, argduo.cdr);

            step.run.env = ktx.env;
            step.give(.exp, letexp);
        }
    }

    fn IF(step: *Step, ktx: Row(.ktx)) !void {
        const argduo = try step.heap.row(.duo, ktx.arg);
        const p = step.run.val != nil;

        step.run.way = ktx.hop;
        step.run.env = ktx.env;
        step.give(.exp, if (p) argduo.car else argduo.cdr);
    }
};

fn scanLetAcc(
    heap: *Heap,
    env: u32,
    val: u32,
    acc: u32,
    exp: *u32,
) !u32 {
    // We have evaluated the final value of a LET form.  Now we
    // build up the scope from the accumulated bindings.

    var scope: std.ArrayList(u32) = .empty;
    defer scope.deinit(heap.orb);

    const accduo = try heap.row(.duo, acc);
    const letsym = accduo.car;

    try scope.append(heap.orb, letsym);
    try scope.append(heap.orb, val);

    {
        var curduo = try heap.row(.duo, accduo.cdr);
        while (curduo.cdr != nil) {
            const cdrduo = try heap.row(.duo, curduo.cdr);
            const curval = curduo.car;
            const cursym = cdrduo.car;

            try scope.append(heap.orb, cursym);
            try scope.append(heap.orb, curval);

            curduo = try heap.row(.duo, cdrduo.cdr);
        }

        exp.* = curduo.car;
    }

    return heap.cons(try heap.newv32(scope.items), env);
}

pub fn execKtx(step: *Step, ktx: Row(.ktx)) !void {
    if (ktx.fun == step.heap.kwd.DO)
        try Ktx.DO(step, ktx)
    else if (ktx.fun == step.heap.kwd.IF)
        try Ktx.IF(step, ktx)
    else if (ktx.fun == step.heap.kwd.LET)
        try Ktx.LET(step, ktx)
    else if (ktx.fun == step.heap.kwd.EVAL)
        try Ktx.EVAL(step, ktx)
    else switch (tagOf(ktx.fun)) {
        .jet => return Ktx.funargs(step, ktx),
        .fun => return Ktx.funargs(step, ktx),

        else => {
            try Sexp.warn("exec ktx", step.heap, ktx.fun);
            unreachable;
        },
    }
}

pub const ListKind = enum { proper, dotted };
pub const List = union(ListKind) {
    proper: std.ArrayList(u32),
    dotted: std.ArrayList(u32),

    pub fn isDotted(this: List) bool {
        return switch (this) {
            .proper => false,
            .dotted => true,
        };
    }

    pub fn arrayList(this: *List) *std.ArrayList(u32) {
        return switch (this.*) {
            .proper => |*xs| xs,
            .dotted => |*xs| xs,
        };
    }

    pub fn deinit(this: *List, allocator: std.mem.Allocator) void {
        switch (this.*) {
            .proper => |*xs| xs.deinit(allocator),
            .dotted => |*xs| xs.deinit(allocator),
        }
    }
};

pub fn scanListAlloc(step: *Step, list: u32) !std.ArrayList(u32) {
    return switch (try scanListAllocAllowDotted(step.heap, step.tmp, list)) {
        .proper => |xs| xs,
        .dotted => Oof.Err,
    };
}

pub fn scanListAllocAllowDotted(heap: *Heap, tmp: Wisp.Orb, list: u32) !List {
    var xs = try std.ArrayList(u32).initCapacity(tmp, 64);
    errdefer xs.deinit(tmp);

    var cur = list;
    var cells: usize = 0;
    while (tagOf(cur) == .duo) {
        const duo = try heap.row(.duo, cur);
        try xs.append(tmp, duo.car);
        cur = duo.cdr;
        if (comptime Profile.enabled) cells += 1;
    }
    Profile.recordListScan(cells);

    if (cur == nil) {
        return List{ .proper = xs };
    } else {
        try xs.append(tmp, cur);
        return List{ .dotted = xs };
    }
}

pub fn scanList(
    heap: *Heap,
    buffer: []u32,
    reverse: bool,
    list: u32,
) ![]u32 {
    var i: usize = 0;
    var cur = list;
    while (cur != nil) {
        const cons = try heap.row(.duo, cur);
        buffer[i] = cons.car;
        cur = cons.cdr;
        i += 1;
    }

    const slice = buffer[0..i];
    if (reverse) {
        std.mem.reverse(u32, slice);
    }
    return slice;
}

pub fn give(step: *Step, status: Status, x: u32) void {
    step.run.val = nah;
    step.run.exp = nah;

    switch (status) {
        .val => step.run.val = x,
        .exp => step.run.exp = x,
    }
}

fn cast(
    comptime tag: Jets.FnTag,
    jet: Jets.Op,
) tag.functionType() {
    return tag.cast(jet.fun);
}

fn invalidArgumentCount(step: *Step, fun: u32) !void {
    try step.fail(&[_]u32{
        step.heap.kwd.@"PROGRAM-ERROR",
        step.heap.kwd.@"INVALID-ARGUMENT-COUNT",
        fun,
    });
}

pub fn failTypeMismatch(step: *Step, arg: u32, expected: u32) !void {
    try step.fail(&.{
        step.heap.kwd.@"PROGRAM-ERROR",
        step.heap.kwd.@"TYPE-MISMATCH",
        expected,
        arg,
    });
}

fn oper(step: *Step, jet: u32, arg: u32, rev: bool) !void {
    if (step.invokeJet(jet, arg, rev)) {
        return;
    } else |err| {
        const condition = if (step.run.err == nil)
            try step.heap.newv32(&.{
                step.heap.kwd.@"LOW-LEVEL-ERROR",
                try step.heap.newv08(@errorName(err)),
            })
        else
            step.run.err;

        step.run.err = try step.heap.newv32(&.{
            step.heap.kwd.@"BUILTIN-FAILURE",
            jet,
            condition,
        });

        return err;
    }
}

fn operValues(step: *Step, jet: u32, args: []u32) !void {
    if (step.invokeJetValues(jet, args)) {
        return;
    } else |err| {
        const condition = if (step.run.err == nil)
            try step.heap.newv32(&.{
                step.heap.kwd.@"LOW-LEVEL-ERROR",
                try step.heap.newv08(@errorName(err)),
            })
        else
            step.run.err;

        step.run.err = try step.heap.newv32(&.{
            step.heap.kwd.@"BUILTIN-FAILURE",
            jet,
            condition,
        });

        return err;
    }
}

fn invokeJet(step: *Step, jet: u32, arg: u32, rev: bool) !void {
    var list = try step.scanListAlloc(arg);
    defer list.deinit(step.tmp);
    if (rev) {
        Profile.recordListReverse(list.items.len);
        std.mem.reverse(u32, list.items);
    }
    try step.invokeJetValues(jet, list.items);
}

fn invokeJetValues(step: *Step, jet: u32, args: []u32) !void {
    const idx = Wisp.Imm.from(jet).idx;
    const def = Jets.jets[idx];
    if (def.ambient and step.heap.service != null) return error.AccessDenied;
    // JS can synchronously call Wisp with an outer run and borrowed words
    // still on the stack. Ordinary top-level event handlers can collect.
    const web = Wisp.browser and Jets.isWeb(idx);
    const was_inhibited = step.heap.inhibit_gc;
    if (web) step.heap.inhibit_gc = true;
    defer if (web) {
        step.heap.inhibit_gc = was_inhibited;
    };
    Profile.recordCall(.jet);
    Profile.recordCallArity(args.len);

    switch (def.tag) {
        .f0x => {
            // Slice-taking jets may allocate another heap vector,
            // relocating the backing store of the argument state.
            const stable = try step.tmp.dupe(u32, args);
            defer step.tmp.free(stable);
            const fun = cast(.f0x, def);
            try fun(step, stable);
        },

        .f0r => {
            const fun = cast(.f0r, def);
            try fun(step, .{ .arg = try Wisp.list(step.heap, args) });
        },

        .f1r => {
            if (args.len < 1) return step.invalidArgumentCount(jet);
            const fun = cast(.f1r, def);
            try fun(
                step,
                args[0],
                .{ .arg = try Wisp.list(step.heap, args[1..]) },
            );
        },

        .f1x => {
            if (args.len < 1) return step.invalidArgumentCount(jet);
            const stable = try step.tmp.dupe(u32, args);
            defer step.tmp.free(stable);
            const fun = cast(.f1x, def);
            try fun(step, stable[0], stable[1..]);
        },

        .f2x => {
            if (args.len < 2) {
                return step.invalidArgumentCount(jet);
            } else {
                const stable = try step.tmp.dupe(u32, args);
                defer step.tmp.free(stable);
                const fun = cast(.f2x, def);
                try fun(
                    step,
                    stable[0],
                    stable[1],
                    stable[2..],
                );
            }
        },

        .f0 => {
            if (args.len == 0) {
                const fun = cast(.f0, def);
                try fun(step);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },

        .f1 => {
            if (args.len == 1) {
                const fun = cast(.f1, def);
                try fun(step, args[0]);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },

        .f2 => {
            if (args.len == 2) {
                const fun = cast(.f2, def);
                try fun(step, args[0], args[1]);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },

        .f3 => {
            if (args.len == 3) {
                const fun = cast(.f3, def);
                try fun(step, args[0], args[1], args[2]);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },

        .f4 => {
            if (args.len == 4) {
                const fun = cast(.f4, def);
                try fun(step, args[0], args[1], args[2], args[3]);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },

        // XXX: I know this is horrible.  I'm going to refactor it later...
        .f5 => {
            if (args.len == 5) {
                const fun = cast(.f5, def);
                try fun(step, args[0], args[1], args[2], args[3], args[4]);
            } else {
                try step.invalidArgumentCount(jet);
            }
        },
    }
    if (web and step.run.val == Wisp.zap) return error.HostException;
}

pub fn stepOver(heap: *Heap, run: *Run, limit: u32) !void {
    const breakpoint = try Continuation.snapshot(heap, Continuation.Context.fromRun(run.*));
    _ = try evaluateUntilSpecificContinuation(
        heap,
        run,
        limit,
        breakpoint,
    );

    try once(heap, run);
}

pub fn getParentContinuation(heap: *Heap, way: u32) !u32 {
    return switch (tagOf(way)) {
        .ktx => (try Continuation.view(heap, way)).hop,
        .duo => heap.get(.duo, .cdr, way),
        else => error.BadParentContinuation,
    };
}

pub fn stepOut(heap: *Heap, run: *Run, limit: u32) !void {
    const ctx = try Continuation.snapshot(heap, Continuation.Context.fromRun(run.*));
    const breakpoint = if (ctx == top) top else try getParentContinuation(heap, ctx);
    _ = try evaluateUntilSpecificContinuation(
        heap,
        run,
        limit,
        breakpoint,
    );
}

pub fn evaluateUntilSpecificContinuation(
    heap: *Heap,
    run: *Run,
    limit: u32,
    breakpoint: u32,
) !u32 {
    return evaluateLoop(heap, run, limit, breakpoint, false);
}

pub const Slice = struct {
    parent: ?*Slice,
    ptr: u32,
    run: *Run,
    remaining: u32,
    collect_at: usize,
};

fn checkIdle(heap: *Heap, ptr: u32) !void {
    if (tagOf(ptr) != .run) return error.ExpectedRun;
    var cursor = heap.driving;
    var depth: usize = 0;
    while (cursor) |active| : (cursor = active.parent) {
        if (active.ptr == ptr) return error.ActiveRun;
        depth += 1;
        if (depth >= 8) return error.EngineNestingLimit;
    }
}

/// A guest-driven run borrows its caller's native stack. Commit the run
/// before letting the outer evaluator move any of the caller's words.
/// A null budget is the debugger's single source step, never a VM call.
pub fn advance(heap: *Heap, ptr: u32, budget: ?u32) anyerror!enum { paused, done, failed } {
    try checkIdle(heap, ptr);
    var run = try heap.row(.run, ptr);
    if (budget) |n| {
        if (run.err != nil) return .failed;
        if (run.val != nah and run.way == top and run.meta == top) return .done;
        if (n == 0) return .paused;
    }

    const parent = heap.driving;
    const available = if (parent) |p| p.remaining else std.math.maxInt(u32);
    const fuel = @min(available, budget orelse available);
    var slice = Slice{
        .parent = parent,
        .ptr = ptr,
        .run = &run,
        .remaining = fuel,
        // A finite debugger step or synchronous JS reentry can already
        // be over budget. Still allow progress until the owner can GC.
        .collect_at = if (parent) |p| p.collect_at else @max(heap.gc_budget, heap.allocated +| 1),
    };
    const inhibited = heap.inhibit_gc;
    heap.driving = &slice;
    heap.inhibit_gc = true;
    defer {
        heap.inhibit_gc = inhibited;
        heap.driving = parent;
        if (parent) |p| p.remaining -= fuel - slice.remaining;
    }
    if (budget == null) {
        try once(heap, &run);
        try heap.put(.run, ptr, run);
        return .paused;
    }
    const result = evaluate(heap, &run, 0);
    try heap.put(.run, ptr, run);
    if (result) |_| return .done else |err| switch (err) {
        error.Yielded => return if (run.val != nah and run.way == top and run.meta == top) .done else .paused,
        error.Interrupted, error.HeapLimit, error.HostException, error.OutOfMemory => return err,
        else => if (run.err != nil) return .failed else return err,
    }
}

/// Shared by the source loop and compiled calls. A VM stop first restores
/// source frames, so the stop condition must remain true on the next poll.
pub inline fn shouldYield(step: *Step) !bool {
    const heap = step.heap;
    if (heap.service) |service| {
        try service.check();
        if (step.allow_bytecode and service.shouldYield()) return true;
    }
    if (heap.driving) |slice| {
        // Reentrant JS calls and LOAD own separate, synchronous runs.
        if (slice.run != step.run) return false;
        if (slice.remaining == 0 or heap.please_tidy or heap.allocated >= slice.collect_at) return true;
        slice.remaining -= 1;
    }
    return false;
}

fn evaluateLoop(heap: *Heap, run: *Run, limit: u32, breakpoint: u32, allow_bytecode: bool) !u32 {
    if (run.err != nil) return error.ErrorAlreadyPresent;

    var stop = try Continuation.context(heap, breakpoint);
    try heap.roots.append(heap.orb, &stop.way);
    defer _ = heap.roots.pop();
    try heap.roots.append(heap.orb, &stop.meta);
    defer _ = heap.roots.pop();

    var buf: [4096]u8 = undefined;
    var tmp = std.heap.BufferFirstAllocator.init(&buf, heap.orb);

    var step = Step{
        .heap = heap,
        .run = run,
        .tmp = tmp.allocator(),
        .allow_bytecode = allow_bytecode,
    };

    var i: u32 = 0;
    while (true) {
        if (limit > 0 and i >= limit) break;
        if (try step.shouldYield()) return error.Yielded;

        if ((heap.please_tidy and !heap.inhibit_gc) or (limit == 0 and heap.needsCollection())) {
            try step.collect(null);
        }

        if (run.val != nah and ((run.way == top and run.meta == top) or
            try Continuation.same(heap, Continuation.Context.fromRun(run.*), stop)))
        {
            return run.val;
        }

        Profile.evaluatorStep();
        if (step.attemptOneStep() catch |e| step.handleError(e)) {
            if (limit != 0) i += 1;
        } else |err| {
            if (run.err == nil) {
                run.err = try heap.newv32(
                    &[_]u32{
                        heap.kwd.@"LOW-LEVEL-ERROR",
                        try step.heap.newv08(@errorName(err)),
                    },
                );
            }
            return err;
        }
    }

    try step.fail(&[_]u32{step.heap.kwd.EXHAUSTED});

    return Oof.Ugh;
}

pub fn evaluate(heap: *Heap, run: *Run, limit: u32) !u32 {
    return evaluateLoop(heap, run, limit, top, limit == 0);
}

pub fn collect(step: *Step, roots: ?Bytecode.Roots) anyerror!void {
    const h = step.heap;
    const started = if (comptime Profile.time_gc) Profile.beginGc(h.cap, h.bytesize()) else 0;
    defer Profile.leaveGc();
    var gc = try Tidy.init(h);
    var buf: [8192]u8 = undefined;
    var scratch = std.heap.BufferFirstAllocator.init(&buf, h.orb);
    if (Heap.nursery != 0) {
        gc.minor = !h.please_tidy and h.generation.promotion_budget != 0;
        if (gc.minor) gc.new.orb = scratch.allocator();
    }
    if (!gc.minor) try reserveSurvivors(&gc);
    try step.moveRoots(&gc, roots);
    try gc.scan();
    if (Heap.nursery != 0 and gc.minor) {
        gc.restoring = true;
        try step.moveRoots(&gc, roots);
    }
    const minor = gc.minor;
    h.* = gc.done();
    if (comptime Profile.time_gc) Profile.finishGc(h.cap, started, h.bytesize());
    if (h.service) |service| if (h.bytesize() > service.max_bytes) {
        // Promoted garbage counts until a full collection says otherwise.
        if (!minor) return error.HeapLimit;
        h.please_tidy = true;
        return step.collect(roots);
    };
}

fn reserveSurvivors(gc: *Tidy) !void {
    // At the end of a collection each scan cursor equals the live length.
    // Mutator allocations leave these cursors alone until the next flip.
    const root = @import("root");
    if (comptime @hasDecl(root, "reserve_survivors") and root.reserve_survivors) {
        inline for (Wisp.pointerTags) |tag| {
            try gc.new.tab(tag).list.ensureTotalCapacity(gc.new.orb, gc.old.tab(tag).scan);
        }
        try gc.new.v32.list.ensureTotalCapacity(gc.new.orb, gc.old.v32.scan);
    }
}

fn moveRoots(step: *Step, gc: *Tidy, roots: ?Bytecode.Roots) !void {
    try gc.root();
    try gc.move(&step.run.err);
    try gc.move(&step.run.env);
    try gc.move(&step.run.way);
    try gc.move(&step.run.meta);
    try gc.move(&step.run.val);
    try gc.move(&step.run.exp);

    for (step.heap.roots.items) |x| {
        try gc.move(x);
    }
    if (roots) |live| try live.move(gc);
    if (Heap.nursery != 0 and gc.minor) try gc.remembered();
}

pub fn newTestHeap() !Heap {
    return try Heap.fromEmbeddedCore(std.testing.allocator, std.testing.io);
}

test "allocation pressure spans evaluations and waits for an unbounded safe point" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const before = heap.bytesize();
    const vector = try heap.newv32(&.{ 3, 4 });
    _ = try heap.clonev32(vector);
    _ = try heap.newv08("abc");
    _ = try heap.cons(1, 2);
    try expectEqual(heap.bytesize() - before, heap.allocated);
    heap.gc_budget = heap.allocated + 12;
    var run = initRun(17);
    try expectEqual(17, try evaluate(&heap, &run, 0));
    try std.testing.expect(!heap.needsCollection());
    _ = try heap.filledv32(1, 5);
    try std.testing.expect(heap.needsCollection());
    run = initRun(18);
    try expectEqual(18, try evaluate(&heap, &run, 10));
    try std.testing.expect(heap.needsCollection());
    heap.inhibit_gc = true;
    run = initRun(19);
    try expectEqual(19, try evaluate(&heap, &run, 0));
    heap.inhibit_gc = false;
    try std.testing.expect(heap.needsCollection());
    run = initRun(20);
    try expectEqual(20, try evaluate(&heap, &run, 0));
    try expectEqual(0, heap.allocated);
}

test "nursery preserves old stores, shared roots and cycles in both eras" {
    if (Heap.nursery == 0) return error.SkipZigTest;
    var heap = try newTestHeap();
    defer heap.deinit();
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    var holder = try heap.cons(try heap.newv32(&.{nil}), try heap.new(.run, initRun(nil)));
    try heap.roots.append(heap.orb, &holder);
    defer _ = heap.roots.pop();

    for (0..2) |_| {
        const era = heap.era;
        heap.please_tidy = true;
        try step.collect(null);
        try expectEqual(era.flip(), heap.era);
        const old = holder;
        const pair = try heap.row(.duo, holder);
        const baseline = heap.vat.duo.list.len;
        // Ensure every surviving index changes. No stack local except the
        // duplicate root is visible to the collector.
        _ = try heap.filledv32(50, nil);
        _ = try heap.cons(0, nil);
        const child = try heap.cons(21, nil);
        const nested = try heap.newv32(&.{ child, child, holder });
        try heap.set(.duo, .cdr, child, nested);
        (try heap.v32slice(pair.car))[0] = nested;
        try heap.put(.run, pair.cdr, initRun(try heap.cons(22, nil)));
        var shared = try heap.cons(23, nil);
        try heap.roots.appendSlice(heap.orb, &.{ &shared, &shared });
        defer heap.roots.items.len -= 2;
        try step.collect(null);
        try expectEqual(old, holder);
        try expectEqual(baseline + 3, heap.vat.duo.list.len);
        try expectEqual(23, (try heap.row(.duo, shared)).car);
        try expectEqual(22, (try heap.row(.duo, (try heap.row(.run, pair.cdr)).exp)).car);
        const moved = (try heap.v32view(pair.car))[0];
        const refs = try heap.v32view(moved);
        try expectEqual(refs[0], refs[1]);
        try expectEqual(old, refs[2]);
        try expectEqual(moved, (try heap.row(.duo, refs[0])).cdr);

        // The promoted pair is now old. A write through its address must
        // keep the next young object alive without scanning the old graph.
        _ = try heap.cons(0, nil);
        const next = try heap.cons(24, nil);
        (try heap.getptr(.duo, .car, refs[0])).* = next;
        try step.collect(null);
        const link = (try heap.v32view(moved))[0];
        try expectEqual(24, (try heap.row(.duo, (try heap.row(.duo, link)).car)).car);
    }
}

test "nursery eventually releases old garbage even with no young survivors" {
    if (Heap.nursery == 0) return error.SkipZigTest;
    var heap = try newTestHeap();
    defer heap.deinit();
    const baseline = heap.vat.duo.list.len;
    var run = initRun(try heap.cons(42, nil));
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    try step.collect(null);
    const era = heap.era;
    try expectEqual(baseline + 1, heap.vat.duo.list.len);

    run = initRun(0);
    heap.generation.promotion_budget = 2;
    for (0..2) |_| {
        _ = try heap.cons(1, nil);
        try step.collect(null);
        try expectEqual(era, heap.era);
        try expectEqual(baseline + 1, heap.vat.duo.list.len);
    }
    try step.collect(null);
    try expectEqual(era.flip(), heap.era);
    try expectEqual(baseline, heap.vat.duo.list.len);
}

test "step evaluates string" {
    var heap = try newTestHeap();
    defer heap.deinit();

    const exp = try heap.newv08("foo");
    var run = initRun(exp);

    try once(&heap, &run);
    try expectEqual(exp, run.val);
    try expectEqual(nah, run.exp);
}

test "step evaluates variable" {
    var heap = try newTestHeap();
    defer heap.deinit();

    const x = try heap.intern("X", heap.base);
    const foo = try heap.newv08("foo");

    var run = initRun(x);

    try heap.set(.sym, .val, x, foo);

    try once(&heap, &run);

    try expectEqual(foo, run.val);
    try expectEqual(nah, run.exp);
}

pub fn evalString(heap: *Heap, src: []const u8) !u32 {
    const exp = try Sexp.read(heap, src);
    var run = initRun(exp);

    if (evaluate(heap, &run, 1_000_000)) |val| {
        return val;
    } else |e| {
        try Sexp.warn("Error", heap, run.err);
        return e;
    }
}

pub fn expectEvalHeap(heap: *Heap, want: []const u8, src: []const u8) !void {
    if (evalString(heap, src)) |val| {
        const valueString = try Sexp.printAlloc(heap.orb, heap, val);

        defer heap.orb.free(valueString);

        const wantValue = try Sexp.read(heap, want);
        const wantString = try Sexp.printAlloc(heap.orb, heap, wantValue);

        defer heap.orb.free(wantString);

        try expectEqualStrings(wantString, valueString);
    } else |e| {
        return e;
    }
}

pub fn expectEval(want: []const u8, src: []const u8) !void {
    var heap = try newTestHeap();
    defer heap.deinit();

    try expectEvalHeap(&heap, want, src);
}

test "(+ 1 2 3) => 6" {
    try expectEval("6", "(+ 1 2 3)");
}

test "(+ (+ 1 2) (+ 3 4))" {
    try expectEval("10", "(+ (+ 1 2) (+ 3 4))");
}

test "(head (cons 1 2)) => 1" {
    try expectEval("1", "(head (cons 1 2))");
}

test "(tail (cons 1 2)) => 2" {
    try expectEval("2", "(tail (cons 1 2))");
}

test "nil => nil" {
    try expectEval("nil", "nil");
}

test "if" {
    try expectEval("0", "(if nil 1 0)");
    try expectEval("1", "(if t 1 0)");
}

test "do" {
    try expectEval("3", "(do 1 2 3)");
}

test "returning" {
    try expectEval("1", "(returning 1 2 3)");
}

test "quote" {
    try expectEval("(1 2 3)", "(quote (1 2 3))");
}

test "abbreviated quote" {
    try expectEval("(1 2 3)", "'(1 2 3)");
}

test "let" {
    try expectEval(
        "3",
        "(let ((a 1) (b 2)) (+ a b))",
    );
}

test "lexical bindings take precedence over dynamic bindings for reads and writes" {
    try expectEval("(2 4 10 1)",
        \\(do
        \\  (defparameter scope-x 100)
        \\  (binding ((scope-x 10))
        \\    (list
        \\      (let ((scope-x 1)) (set! scope-x 2) scope-x)
        \\      (call (fn (scope-x) (set! scope-x (+ scope-x 1)) scope-x) 3)
        \\      scope-x
        \\      (let ((scope-x 1))
        \\        (let ((scope-x 2) (seen scope-x)) seen)))))
    );
}

test "dynamic declarations cannot redirect captured lexical reads or writes" {
    try expectEval("(2 100 (3 10 10) (4 100 100))",
        \\(do
        \\  (defvar scope-toggle 100)
        \\  (let ((closed
        \\          (let ((scope-toggle 1))
        \\            (fn ()
        \\              (set! scope-toggle (+ scope-toggle 1))
        \\              scope-toggle)))
        \\        (free (fn () scope-toggle)))
        \\    (binding ((scope-toggle 10))
        \\      (list
        \\        (call closed)
        \\        (call free)
        \\        (do
        \\          (set-symbol-dynamic! 'scope-toggle t)
        \\          (list (call closed)
        \\                (let ((scope-toggle 777)) (call free))
        \\                scope-toggle))
        \\        (do
        \\          (set-symbol-dynamic! 'scope-toggle nil)
        \\          (list (call closed) (call free) scope-toggle))))))
    );
}

test "multi-shot lexical assignment stays lexical under a same-named dynamic binding" {
    try expectEval("(PAUSE (2 10) (3 10) 100)",
        \\(do
        \\  (defparameter scope-resume 100)
        \\  (let ((saved nil) (free (fn () scope-resume)))
        \\    (let ((initial
        \\            (call-with-prompt 'save-scope
        \\              (fn ()
        \\                (let ((scope-resume 1))
        \\                  (binding ((scope-resume 10))
        \\                    (send! 'save-scope 'pause)
        \\                    (set! scope-resume (+ scope-resume 1))
        \\                    (list scope-resume (call free)))))
        \\              (fn (v k) (do (set! saved k) v)))))
        \\      (list initial (call saved nil) (call saved nil) scope-resume))))
    );
}

test "calling a closure" {
    try expectEval("13",
        \\ (do
        \\   (let ((ten 10))
        \\     (set-symbol-function! 'foo (fn (x y) (+ ten x y))))
        \\   (foo 1 2))
    );
}

test "calling a macro closure" {
    try expectEval("3",
        \\ (do
        \\   (set-symbol-function! 'frob
        \\      (%macro-fn (x y z)
        \\        (list y x z)))
        \\   (frob 1 + 2))
    );
}

test "EVAL uses global lexical scope without capturing or modifying caller locals" {
    try expectEval("(100 101 1 101 8 1)",
        \\(do
        \\  (defvar eval-x 100)
        \\  (let ((eval-x 1))
        \\    (list (eval 'eval-x)
        \\          (eval '(set! eval-x 101))
        \\          eval-x
        \\          (call (eval '(fn () eval-x)))
        \\          (eval '(let ((eval-x 7)) (set! eval-x 8) eval-x))
        \\          eval-x)))
    );
    // Macro-result evaluation is not public EVAL: its result
    // still executes in the lexical environment of the call site.
    try expectEval("37",
        \\(do
        \\  (set-symbol-function! 'scope-macro (%macro-fn () 'scope-local))
        \\  (let ((scope-local 37)) (scope-macro)))
    );
}

test "EVAL retains dynamic bindings while excluding same-named caller locals" {
    try expectEval("(10 11 1 11 1)",
        \\(do
        \\  (defparameter eval-dynamic 100)
        \\  (let ((eval-dynamic 1))
        \\    (binding ((eval-dynamic 10))
        \\      (list (eval 'eval-dynamic)
        \\            (eval '(set! eval-dynamic 11))
        \\            eval-dynamic
        \\            (call (eval '(fn () eval-dynamic)))
        \\            eval-dynamic))))
    );
}

test "EVAL retains effects and resumes into the caller lexical environment" {
    try expectEval("(2 (105 37) (109 37))",
        \\(let ((saved nil))
        \\  (let ((initial
        \\          (call-with-prompt 'eval-request
        \\            (fn ()
        \\              (let ((caller-local 37))
        \\                (list (eval '(+ 100 (send! 'eval-request 2)))
        \\                      caller-local)))
        \\            (fn (v k) (do (set! saved k) v)))))
        \\    (list initial (call saved 5) (call saved 9))))
    );
    try expectEval("\"eval WORLD\\n\"",
        \\(call-with-effect-handler 'capture
        \\  (fn ()
        \\    (binding ((*standard-output* 'capture))
        \\      (eval '(do (write "eval ") (print 'world) ""))))
        \\  (fn (request resume raise)
        \\    (string-append
        \\      (apply #'string-append (tail request))
        \\      (call resume nil))))
    );
    try expectEval("EVAL-FAILURE",
        \\(try (eval '(error 'eval-failure))
        \\  (catch (condition restart) (head condition)))
    );
}

test "live redefinition affects new calls but not saved or suspended callees" {
    try expectEval("(PAUSED 102 3 6 10 103 1003)",
        \\(do
        \\  (defun live-target (x) (+ x 1))
        \\  (defun live-caller (x) (live-target x))
        \\  (let ((old #'live-target) (saved nil))
        \\    (let ((initial
        \\            (call-with-prompt 'save-call
        \\              (fn () (live-target (send! 'save-call 'paused)))
        \\              (fn (v k) (do (set! saved k) v)))))
        \\      (defun live-target (x) (+ x 100))
        \\      (list initial (live-caller 2) (call old 2)
        \\            (call saved 5) (call saved 9)
        \\            (live-target
        \\              (do (set-symbol-function! 'live-target (fn (x) (+ x 1000)))
        \\                  3))
        \\            (live-caller 3)))))
    );
}

test "a suspended call keeps its callee and values but reads live code and remaining forms" {
    try expectEval("(pause t 1 (old 1 7 1) (patched 1 8 41) new 1)",
        \\(do
        \\  (defun emit (a b c) (list 'old a b c))
        \\  (let ((k nil) (n 0) (old #'emit))
        \\    (let ((initial
        \\            (call-with-prompt 'stop
        \\              (fn () (emit (do (set! n (+ n 1)) n)
        \\                           (send-with-default! 'stop 'pause nil)
        \\                           n))
        \\              (fn (v way) (do (set! k way) v)))))
        \\      (defun emit (a b c) 'new)
        \\      (list initial (eq? (ktx-fun k) old) (ktx-pos k)
        \\            (call k 7)
        \\            (do (set-code! old '(list 'patched a b c))
        \\                (set-head! (ktx-arg k) '(+ n 40))
        \\                (call k 8))
        \\            (emit 1 2 3) n))))
    );
}

test "bytecode exit survives code disposal, GC, tape and two source resumes" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do
        \\  (defvar *saved* nil)
        \\  (defun emit (a b c) (list 'old a b c))
        \\  (defvar *old* #'emit)
        \\  (defun work (n)
        \\    (emit (do (set! n (+ n 1)) n)
        \\          (send-with-default! 'stop 'pause nil)
        \\          (do (set! n (+ n 1)) n)))
        \\  #'work)
    );
    const handler = try evalString(&heap, "(fn (v k) (do (set! *saved* k) v))");
    var run = initRun(nil);
    run.meta = try Continuation.boundary(&heap, run, heap.kwd.PROMPT, try Sexp.read(&heap, "stop"), handler);
    {
        var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
        defer cache.arena.deinit();
        var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
        const result = (try Bytecode.enter(&cache, &step, worker, &.{0})).?;
        try std.testing.expect(result.exited);
    }
    // The send targets a heap prompt. Its already evaluated operands are
    // ready for the source jet; the caller below it must still be intact.
    const send = try heap.row(.ktx, run.way);
    try expectEqual(try evalString(&heap, "#'send-with-default!"), send.fun);
    try expectEqual(nil, run.val);
    const pending = try heap.row(.ktx, send.hop);
    try expectEqual(try evalString(&heap, "*old*"), pending.fun);
    try std.testing.expectEqualSlices(u32, &.{ 1, 1, nil, nil }, try heap.v32slice(pending.acc));
    try expectEqual(try Sexp.read(&heap, "pause"), try evaluate(&heap, &run, 1000));
    try Tidy.gc(&heap, &.{});
    const bytes = try heap.orb.alloc(u8, Tape.byteSize(&heap));
    defer heap.orb.free(bytes);
    _ = try Tape.writeToMemory(&heap, bytes);
    var clone = try Tape.loadFromMemory(std.testing.allocator, std.testing.io, bytes);
    defer clone.deinit();
    try expectEvalHeap(&clone, "((old 1 7 2) (patched 1 8 42) new 1 2)",
        \\(do
        \\  (defun emit (a b c) 'new)
        \\  (list (call *saved* 7)
        \\        (do (set-code! *old* '(list 'patched a b c))
        \\            (set-head! (ktx-arg *saved*) '(+ n 40))
        \\            (gc)
        \\            (call *saved* 8))
        \\        (emit 1 2 3) (function-call-count #'work) (function-call-count *old*)))
    );
}

test "bytecode aborts to the nearest prompt without publishing discarded segments" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(fn (x)
        \\  (call-with-prompt 'stop
        \\    (fn () (+ 10 (call-with-prompt 'stop
        \\                   (fn () (+ 100 (send! 'stop x)))
        \\                   (fn (v k) v))))
        \\    (fn (v k) 1)))
    );
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    // Count allocations without subtracting garbage from setup.
    heap.inhibit_gc = true;
    const before = heap.tab(.ktx).list.len;
    const functions = heap.tab(.fun).list.len;
    const result = (try Bytecode.enter(&cache, &step, worker, &.{7})).?;
    try std.testing.expect(!result.exited);
    try expectEqual(@as(u32, 17), run.val);
    try expectEqual(before, heap.tab(.ktx).list.len);
    try expectEqual(functions, heap.tab(.fun).list.len);
}

test "bytecode closures share nested LET stores across GC and later code edits" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do (defvar *readers* nil)
        \\    (fn (x f)
        \\      (let ((y 2) (hidden 41))
        \\        (set! y (+ y x))
        \\        (let ((z 7) (y (+ y 1)))
        \\          (set! f (if (< x 0) (fn () 0) (fn () (list x y z))))
        \\          (set! x 11)
        \\          (set! y 13)
        \\          (call f))
        \\        (list f (fn () (list x y)) (fn (v) (set! x v))))))
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    heap.gc_budget = heap.allocated + 1;
    {
        var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
        defer cache.arena.deinit();
        const result = (try Bytecode.enter(&cache, &step, worker, &.{ 3, nil })).?;
        try std.testing.expect(!result.exited);
    }
    try heap.set(.sym, .val, try Sexp.read(&heap, "*readers*"), run.val);
    try Tidy.gc(&heap, &.{});
    try expectEvalHeap(&heap, "((11 13 7) (11 5) 17 (17 13 7) (17 5) 41)",
        \\(let ((inner (head *readers*)) (outer (second *readers*)))
        \\  (list (call inner) (call outer) (call (third *readers*) 17)
        \\        (call inner) (call outer)
        \\        (do (set-code! inner 'hidden) (call inner))))
    );
}

test "bytecode publishes a direct prompt and the right LET scope on a source exit" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(fn (x)
        \\  (list (let ((x 8))
        \\          (call-with-prompt (do (set! x (+ x 1)) 'stop)
        \\            (fn () (do (env) (set! x (+ x 2)) (send! 'stop x)))
        \\            (fn (v k) (list x v))))
        \\        x))
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    {
        var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
        defer cache.arena.deinit();
        const result = (try Bytecode.enter(&cache, &step, worker, &.{3})).?;
        try std.testing.expect(result.exited);
    }
    try step.collect(null);
    const value = try evaluate(&heap, &run, 1000);
    const text = try Sexp.printAlloc(heap.orb, &heap, value);
    defer heap.orb.free(text);
    try expectEqualStrings("((11 11) 3)", text);
}

test "bytecode shares code across indirect calls but not bindings or call counts" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do (defun reader (n f)
        \\      (set! f (fn () n)) (set! n (+ n 1)) f)
        \\    (defun read-one (f) (call f))
        \\    (fn ()
        \\      (let ((a (reader 4 nil)) (b (reader 8 nil)) (c (fn () 71)))
        \\        (list (read-one a) (read-one b) (read-one c) (read-one a) a b c))))
    );
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    const result = (try Bytecode.enter(&cache, &step, worker, &.{})).?;
    try std.testing.expect(!result.exited);
    var values = try step.scanListAlloc(run.val);
    defer values.deinit(step.tmp);
    try std.testing.expectEqualSlices(u32, &.{ 5, 9, 71, 5 }, values.items[0..4]);
    for (values.items[4..], [_]u32{ 2, 1, 1 }) |fun, count| {
        try expectEqual(count, try heap.get(.fun, .cnt, fun));
    }
}

test "bytecode snapshots crossed prompts and shared closure state for multi-shot resume" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do (defvar *captured* nil)
        \\  (defun fill (m)
        \\    (if (eq? m 0) (send-with-default! 'save 3 nil)
        \\      (do (cons m m) (fill (- m 1)))))
        \\  (fn (n)
        \\    (call-with-prompt 'save
        \\      (fn () (+ 100 (call-with-prompt 'inside
        \\                      (fn () (send-with-default! 'inside
        \\                               (+ n (+ (fill 256) n)) nil))
        \\                      (fn (v k) (+ 10 v)))))
        \\      (fn (v k) (list k (fn (x) (set! n x)))))))
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    // Force a moving collection while both guards and the suspended
    // operand of the inner send are live.
    heap.gc_budget = heap.allocated + 1024;
    {
        var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
        defer cache.arena.deinit();
        const result = (try Bytecode.enter(&cache, &step, worker, &.{5})).?;
        try std.testing.expect(!result.exited);
    }
    try heap.set(.sym, .val, try Sexp.read(&heap, "*captured*"), run.val);
    try Tidy.gc(&heap, &.{});
    try expectEvalHeap(&heap, "(121 9 126)",
        \\(list (call (head *captured*) 1)
        \\      (call (head (tail *captured*)) 9)
        \\      (call (head *captured*) 2))
    );
}

test "bytecode GC forwards caller slots and exit recipes before a nested stop" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do
        \\  (defun test-it (x) (if (head x) (env) nil))
        \\  (defun work (n)
        \\    (list (list 'start n)
        \\          (let ((a (list 'a n))
        \\                (b (if (test-it (list n)) (do (set! n (+ n 1)) n) 0))
        \\                (c n))
        \\            (list a b c))
        \\          n))
        \\  #'work)
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    const era = heap.era;
    heap.gc_budget = heap.allocated + 1;
    const budget = if (Heap.nursery != 0) heap.generation.promotion_budget else 0;
    const result = (try Bytecode.enter(&cache, &step, worker, &.{6})).?;
    try std.testing.expect(result.exited);
    if (Heap.nursery != 0) {
        try expectEqual(era, heap.era);
        try std.testing.expect(heap.generation.promotion_budget < budget);
    } else try expectEqual(era.flip(), heap.era);
    const value = try evaluate(&heap, &run, 1000);
    const text = try Sexp.printAlloc(heap.orb, &heap, value);
    defer heap.orb.free(text);
    try expectEqualStrings("((START 6) ((A 6) 7 7) 7)", text);
}

test "bytecode primitive failure delivers the evaluated operands exactly once" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do (defun tick (x) (+ x 1))
        \\    (fn (x) (+ (tick x) (tick 0))))
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    const result = (try Bytecode.enter(&cache, &step, worker, &.{1073741822})).?;
    try std.testing.expect(result.exited);
    try expectEqual(@as(u32, 1), run.val);
    const pending = try heap.row(.ktx, run.way);
    try std.testing.expectEqualSlices(u32, &.{ 1, 1073741823, nil }, try heap.v32slice(pending.acc));
    try std.testing.expectError(Oof.Err, step.attemptOneStep());
    const condition = try heap.v32slice(run.err);
    try expectEqual(heap.kwd.@"BUILTIN-FAILURE", condition[0]);
    try expectEqual(heap.kwd.@"FIXNUM-OVERFLOW", (try heap.v32slice(condition[2]))[0]);
    try expectEvalHeap(&heap, "2", "(function-call-count #'tick)");
}

test "bytecode scalar operands preserve evaluation order and nonadjacent slots on exit" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap, "(fn (x y z) (list (+ x (set! x 4)) (+ z x)))");
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    const result = (try Bytecode.enter(&cache, &step, worker, &.{ 7, 8, 1073741823 })).?;
    try std.testing.expect(result.exited);
    try expectEqual(@as(u32, 4), run.val);
    const add = try heap.row(.ktx, run.way);
    const list = try heap.row(.ktx, add.hop);
    try std.testing.expectEqualSlices(u32, &.{ 1, 1073741823, nil }, try heap.v32view(add.acc));
    try std.testing.expectEqualSlices(u32, &.{ 1, 11, nil }, try heap.v32view(list.acc));
}

test "bytecode retains four singleton DO frames per iteration at capture" {
    var heap = try newTestHeap();
    defer heap.deinit();
    var worker = try evalString(&heap,
        \\(do (defun walk (n)
        \\      (if (eq? n 0) (get/cc)
        \\        (let* ((a n) (b a) (c b) (d c)) (walk (- d 1)))))
        \\    #'walk)
    );
    try heap.roots.append(heap.orb, &worker);
    defer _ = heap.roots.pop();
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    for (0..3) |n| {
        var run = initRun(nil);
        var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
        const result = (try Bytecode.enter(&cache, &step, worker, &.{@intCast(n)})).?;
        try std.testing.expect(result.exited);
        var way = run.way;
        for (0..4 * n) |_| {
            const frame = try heap.row(.ktx, way);
            try expectEqual(heap.kwd.DO, frame.fun);
            try expectEqual(nil, frame.arg);
            way = frame.hop;
        }
        try expectEqual(top, way);
    }
}

test "bytecode sees bounded edits across evaluations and keeps tapes independent" {
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try heap.load(
        \\(defvar *delta* 1)
        \\(defun inner (x) (+ x *delta*))
        \\(defun outer () (inner 9))
    );
    var run = initRun(try Sexp.read(&heap, "(outer)"));
    try expectEqual(10, try evaluate(&heap, &run, 0));
    const bytes = try heap.orb.alloc(u8, Tape.byteSize(&heap));
    defer heap.orb.free(bytes);
    _ = try Tape.writeToMemory(&heap, bytes);
    var clone = try Tape.loadFromMemory(heap.orb, heap.cap, bytes);
    defer clone.deinit();
    if (compiled) try std.testing.expect(heap.code != null and clone.code == null);

    for ([_][]const u8{
        "(set-symbol-value! '*delta* 2)",
        "(set-head! (code #'inner) '-)",
        "(set-tail! (code #'inner) '(x 5))",
        "(set-code! #'inner '(+ x 20))",
        "(set-symbol-function! 'inner (fn (x) (- x 6)))",
    }, [_]u32{ 11, 7, 4, 29, 3 }) |edit, expected| {
        run = initRun(try Sexp.read(&heap, edit));
        _ = try evaluate(&heap, &run, 10_000);
        run = initRun(try Sexp.read(&heap, "(outer)"));
        try expectEqual(expected, try evaluate(&heap, &run, 0));
    }
    try Tidy.gc(&heap, &.{});
    if (compiled) try std.testing.expect(heap.code == null);
    run = initRun(try Sexp.read(&clone, "(outer)"));
    try expectEqual(10, try evaluate(&clone, &run, 0));
    try expectEvalHeap(&clone, "2", "(function-call-count #'outer)");
}

test "bytecode reuses sibling plans, evicts at entry and never roots idle closures" {
    if (!compiled) return error.SkipZigTest;
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try heap.load("(defun reader (x) (fn () x))");
    const baseline = heap.vat.fun.list.len;
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb, .allow_bytecode = true };
    for (0..80) |i| {
        run = initRun(try Sexp.read(&heap, if (i % 2 == 0) "(reader 13)" else "(reader 27)"));
        const closure = try evaluate(&heap, &run, 1000);
        run = initRun(nil);
        try std.testing.expect(try step.enterCompiled(closure, &.{}));
        try expectEqual(@as(u32, if (i % 2 == 0) 13 else 27), run.val);
        try expectEqual(1, try heap.get(.fun, .cnt, closure));
    }
    try expectEqual(1, heap.code.?.program.?.count);
    for (0..64) |i| {
        const value: u32 = @intCast(i);
        const fun = try heap.new(.fun, .{ .par = nil, .exp = value, .env = nil, .sym = nil, .cnt = 0 });
        run = initRun(nil);
        try std.testing.expect(try step.enterCompiled(fun, &.{}));
        try expectEqual(value, run.val);
    }
    try expectEqual(1, heap.code.?.program.?.count);
    const era = heap.era;
    try step.collect(null);
    if (Heap.nursery != 0) try expectEqual(era, heap.era);
    try std.testing.expect(heap.code == null);
    try expectEqual(baseline, heap.vat.fun.list.len);
}

test "bytecode invalidation, window overflow and bounded evaluation" {
    var heap = try newTestHeap();
    defer heap.deinit();
    var run = initRun(try Sexp.read(&heap,
        \\(do (defun inner (x) (+ x 1))
        \\    (defun outer (x) (inner x))
        \\    (defun deep (n) (if (eq? n 0) 0 (+ 1 (deep (- n 1)))))
        \\    (list (outer 10)
        \\          (do (set-head! (code #'inner) '-) (outer 10))
        \\          (do (set-code! #'inner '(+ x 3)) (outer 10))
        \\          (do (set-symbol-function! 'inner (fn (x) (- x 4))) (outer 10))
        \\          (deep 3000) (function-call-count #'deep)))
    ));
    const value = try evaluate(&heap, &run, 0);
    const text = try Sexp.printAlloc(heap.orb, &heap, value);
    defer heap.orb.free(text);
    try expectEqualStrings("(11 9 13 6 3000 3001)", text);
    run = initRun(try Sexp.read(&heap, "(deep 2)"));
    try std.testing.expectError(Oof.Err, evaluate(&heap, &run, 4));
    try expectEqual(heap.kwd.EXHAUSTED, (try heap.v32slice(run.err))[0]);
    try expectEvalHeap(&heap, "3002", "(function-call-count #'deep)");
}

test "(list 1 2 3)" {
    try expectEval("(1 2 3)", "(list 1 2 3)");
}

test "EQ?" {
    try expectEval("T", "(eq? 1 1)");
    try expectEval("NIL", "(eq? 1 2)");
    try expectEval("T", "(eq? 'foo 'foo)");
    try expectEval("NIL", "(eq? 'foo 'bar)");
}

test "DEFUN" {
    try expectEval("(1 . 2)",
        \\ (do (defun f (x y) (cons x y)) (f 1 2))
    );
}

test "base test suite" {
    var heap = try newTestHeap();
    defer heap.deinit();

    try heap.cookTest();
    try expectEvalHeap(&heap, "nil", "(base-test)");
}

test "FUNCALL" {
    try expectEval("(b . a)",
        \\ (call (fn (x y) (cons y x)) 'a 'b)
    );
}

test "APPLY" {
    try expectEval("(a b c)",
        \\ (apply (fn (x y z) (list x y z)) '(a b c))
    );
}

test "defun with &rest" {
    try expectEval("(x . (1 2 3))",
        \\ (do
        \\   (defun foo (x &rest xs) (cons x xs))
        \\   (foo 'x 1 2 3))
    );
}

test "bytecode normalizes rest and optional arguments at every entry, including prompts" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const worker = try evalString(&heap,
        \\(do (defun gather (a &optional b &rest xs) (list a b xs))
        \\    (defun relay (x) (gather x 7 8 9))
        \\    (fn (first &body rest)
        \\      (list rest (gather first) (relay first) (call #'gather 2 3)
        \\            (call (fn (&rest xs) (call (fn () xs))) 4 5)
        \\            (call-with-prompt :p (fn (&optional x) (send! :p 6))
        \\                                (fn (&rest args) args)))))
    );
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    var cache = Bytecode.Cache{ .arena = std.heap.ArenaAllocator.init(heap.orb) };
    defer cache.arena.deinit();
    try std.testing.expect(try Bytecode.enter(&cache, &step, worker, &.{}) == null);
    heap.gc_budget = 0;
    const result = (try Bytecode.enter(&cache, &step, worker, &.{ 1, 10, 11 })).?;
    try std.testing.expect(!result.exited);
    var values = try step.scanListAlloc(run.val);
    defer values.deinit(heap.orb);
    const text = try Sexp.printAlloc(heap.orb, &heap, try Wisp.list(&heap, values.items[0..5]));
    defer heap.orb.free(text);
    try expectEqualStrings("((10 11) (1 NIL NIL) (1 7 (8 9)) (2 3 NIL) (4 5))", text);
    const handler = try heap.row(.duo, values.items[5]);
    try expectEqual(6, handler.car);
    try std.testing.expect(try heap.get(.duo, .car, handler.cdr) != nil);
}

test "defmacro with &rest" {
    try expectEval("(1 2 3)",
        \\ (do
        \\   (defmacro foo (x &rest xs) (cons x xs))
        \\   (foo list 1 2 3))
    );
}

test "MAP with FN" {
    try expectEval("(2 3 4)",
        \\ (map (fn (x) (+ x 1)) '(1 2 3))
    );
}

test "GENKEY!" {
    var heap = try newTestHeap();
    defer heap.deinit();

    const x = try evalString(&heap, "(genkey!)");
    const y = try evalString(&heap, "(genkey!)");

    try std.testing.expect(x != y);
}

test "CALL-WITH-PROMPT" {
    var heap = try newTestHeap();
    defer heap.deinit();

    const x = try evalString(&heap,
        \\(call-with-prompt 'foo
        \\ (fn () 1)
        \\ (fn (v k)
        \\   k))
    );

    try std.testing.expectEqual(x, 1);
}

test "captured argument vectors are independent continuation snapshots" {
    try expectEval(
        \\(pause (before one after) (before two after))
    ,
        \\(do
        \\  (defvar *saved-argument-continuation* nil)
        \\  (let
        \\    ((initial
        \\       (call-with-prompt 'save-arguments
        \\         (fn ()
        \\           (list 'before
        \\                 (send! 'save-arguments 'pause)
        \\                 'after))
        \\         (fn (value continuation)
        \\           (do
        \\             (set! *saved-argument-continuation*
        \\                   continuation)
        \\             value)))))
        \\    (list initial
        \\          (call *saved-argument-continuation* 'one)
        \\          (call *saved-argument-continuation* 'two))))
    );
}

test "CALL-WITH-EFFECT-HANDLER reinstalls its prompt" {
    try expectEval(
        \\50
    ,
        \\(call-with-effect-handler 'ask
        \\  (fn () (+ (send! 'ask 2)
        \\            (send! 'ask 3)))
        \\  (fn (request resume raise)
        \\    (call resume (* request 10))))
    );
}

test "keeping the last resume does not retain previous effects" {
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try evalString(&heap,
        \\(do (defvar *last-resume* nil)
        \\    (defun pulses (n)
        \\      (if (eq? n 0) (+ 10 (send! 'pulse 0))
        \\        (do (send! 'pulse n) (pulses (- n 1)))))
        \\    (defun listen (n)
        \\      (call-with-effect-handler 'pulse (fn () (pulses n))
        \\        (fn (value resume raise)
        \\          (if (eq? value 0) (set! *last-resume* resume) (call resume value))))))
    );
    _ = try evalString(&heap, "(listen 2)");
    try Tidy.gc(&heap, &.{});
    const short = heap.tab(.ktx).list.len;
    _ = try evalString(&heap, "(listen 100)");
    try Tidy.gc(&heap, &.{});
    try expectEqual(short, heap.tab(.ktx).list.len);
    try expectEvalHeap(&heap, "(13 19)", "(list (call *last-resume* 3) (call *last-resume* 9))");
}

test "CALL-WITH-EFFECT-HANDLER resumes after its first evaluation" {
    var heap = try newTestHeap();
    defer heap.deinit();

    _ = try evalString(&heap,
        \\(do
        \\  (defvar *saved-widget-pin* nil)
        \\  (defparameter *widget-resume* nil))
    );
    const first = try evalString(&heap,
        \\(call-with-effect-handler 'widget
        \\  (fn () (do (send! 'widget 'first)
        \\             (send! 'widget 'second)))
        \\  (fn (view resume raise)
        \\    (binding ((*widget-resume* resume))
        \\      (let ((local-resume *widget-resume*))
        \\        (set! *saved-widget-pin*
        \\              (make-pinned-value
        \\               (fn (event)
        \\                 (call local-resume event))))))
        \\    view))
    );
    const first_string = try Sexp.printAlloc(heap.orb, &heap, first);
    defer heap.orb.free(first_string);
    try expectEqualStrings("FIRST", first_string);
    _ = try evalString(&heap, "(gc)");

    const pin = try evalString(&heap, "*saved-widget-pin*");
    const fun = heap.pins.get(Wisp.Imm.from(pin).idx).?;
    const again = try evalString(&heap, "'again");
    const args = try heap.cons(again, nil);
    var run = initRun(nil);
    var buf: [4096]u8 = undefined;
    var tmp = std.heap.BufferFirstAllocator.init(&buf, heap.orb);
    var step = Step{
        .heap = &heap,
        .run = &run,
        .tmp = tmp.allocator(),
    };
    try step.call(fun, args, false);
    const second = try evaluate(&heap, &run, 1_000_000);
    const second_string = try Sexp.printAlloc(heap.orb, &heap, second);
    defer heap.orb.free(second_string);
    try expectEqualStrings("SECOND", second_string);
}

test "CALL-WITH-EFFECT-HANDLER raises into the suspended continuation" {
    try expectEval("(inside (nope 7))",
        \\(try
        \\  (call-with-effect-handler 'ask
        \\    (fn () (try (send! 'ask nil)
        \\             (catch (error restart) (list 'inside error))))
        \\    (fn (request resume raise) (call raise 'nope 7)))
        \\  (catch (error restart) (list 'outside error)))
    );
    try expectEval(
        \\(caught nope)
    ,
        \\(try
        \\  (call-with-effect-handler 'ask
        \\    (fn () (send! 'ask nil))
        \\    (fn (request resume raise)
        \\      (call raise 'nope)))
        \\  (catch (error restart)
        \\    (list 'caught (head error))))
    );
}

test "standard output is a dynamically bound effect" {
    try expectEval(
        \\"hello WORLD\n"
    ,
        \\(call-with-effect-handler 'capture
        \\  (fn ()
        \\    (binding ((*standard-output* 'capture))
        \\      (write "hello ")
        \\      (print 'world)
        \\      ""))
        \\  (fn (request resume raise)
        \\    (string-append
        \\     (apply #'string-append (tail request))
        \\     (call resume nil))))
    );
}

test "standard input is a dynamically bound effect" {
    try expectEval(
        \\42
    ,
        \\(call-with-effect-handler 'answer
        \\  (fn ()
        \\    (binding ((*standard-input* 'answer))
        \\      (+ (read) (read))))
        \\  (fn (request resume raise)
        \\    (call resume (list 21))))
    );
}

test "SYMBOL-NAME" {
    try expectEval(
        \\("FOO" "NIL" "T")
    ,
        \\(map #'symbol-name '(foo nil t))
    );
}

test "short circuit forms evaluate each operand at most once, including SOME?" {
    try expectEval("(t nil 7 9 1 nil 2 3 3)",
        \\(let ((n 0))
        \\  (list (and) (or) (and 7) (or nil 9)
        \\        (or (do (set! n (+ n 1)) n) 2 3 4 5 6 7 8)
        \\        (and t (do (set! n (+ n 1)) nil) (set! n 99) t)
        \\        n (some? (fn (x) (set! n (+ n 1)) n) '(a b)) n))
    );
    try expectEval("(42 9)",
        \\(handle (or (send! :value 1) 9)
        \\  (:value (x k) (list (call k 42) (call k nil))))
    );
}

test "APPEND copies prefixes and shares only the last tail" {
    try expectEval("(nil t (a b c d) nil t (a b) c)",
        \\(let ((xs (list 'a 'b)) (ys (list 'd)))
        \\  (let ((result (append xs nil '(c) ys)))
        \\    (list (append) (eq? xs (append xs)) result (eq? result xs)
        \\          (eq? ys (tail (tail (tail result)))) xs (tail (tail (append xs 'c))))))
    );
}

test "backwards vector iteration visits every element once, including index zero" {
    try expectEval("(1 2 3)",
        \\(let ((seen nil))
        \\  (vector-for-each-backwards (vector) (fn (x) (set! seen 0)))
        \\  (vector-for-each-backwards (vector 1 2 3) (fn (x) (set! seen (cons x seen))))
        \\  seen)
    );
}

test "STRING-SEARCH" {
    try expectEval(
        \\3
    ,
        \\(string-search "FOOBAR!" "BAR")
    );
    try expectEval("(3 nil 5 bounds-error)",
        \\(list (string-search "ab:ab" "ab" 1) (string-search "ab:ab" "ab" 5)
        \\      (string-search "ab:ab" "" 5)
        \\      (try (string-search "ab" "b" (- 0 1)) (catch (e k) (vector-get (vector-get e 2) 0))))
    );
}

test "string utilities preserve empty fields, byte offsets and multiple-byte delimiters" {
    try expectEval(
        \\(("" "café" "" "") ("first" "next" "") "a::b" "" "ab" "xyxyxyxyxy" "abc" empty-separator)
    ,
        \\(list (split-string "::café::::" "::") (split-string "" "/" '("next" "first"))
        \\      (join-strings "::" '("a" "b")) (join-strings "," nil)
        \\      (join-strings "" '("a" "b")) (string-repeat "xy" 5) (string-pad-left "abc" 2 "0")
        \\      (try (split-string "abc" "") (catch (e k) (head e))))
    );
}

test "STRING-SLICE" {
    try expectEval(
        \\"BAR"
    ,
        \\(string-slice "FOOBAR!" 3 (+ 3 3))
    );
    try expectEval("bounds-error",
        \\(try (string-slice "abc" 2 1) (catch (e k) (vector-get (vector-get e 2) 0)))
    );
}

test "STRING-SLICE can grow the pool that owns its input" {
    var heap = try newTestHeap();
    defer heap.deinit();
    const src = try heap.newv08("prefix:payload");
    try heap.v08.appendNTimes(heap.orb, 0, heap.v08.capacity - heap.v08.items.len);
    var run = initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    try Jets.Funs.@"STRING-SLICE"(&step, src, 7, 14);
    try expectEqualStrings("payload", try heap.v08slice(run.val));
}

test "preexpansion walks callback bodies and preserves function metadata" {
    try expectEval(
        \\(future-callee (%fn nil (x &optional y &rest zs) (if x (list y zs) nil)))
    ,
        \\(macroexpand-completely
        \\ '(future-callee (fn (x &optional y &rest zs) (when x (list y zs)))))
    );
    try expectEval("(%fn named (x) (if x x nil))",
        \\(macroexpand-completely '(%fn named (x) (when x x)))
    );
    try expectEval("(%macro-fn (x) (if x x nil))",
        \\(macroexpand-completely '(%macro-fn (x) (when x x)))
    );
    try expectEval("(let ((x (if t 7 nil))) (%fn nil (y) (+ x y)))",
        \\(macroexpand-completely '(let ((x (when t 7))) (fn (y) (+ x y))))
    );
}

test "preexpansion preserves quoted data and unchanged form identity" {
    try expectEval("t",
        \\(let ((form '(list '(fn (when) (when x)) (function when)
        \\                   (%fn named (when) when))))
        \\  (eq? form (macroexpand-completely form)))
    );
    try expectEval("(append (list (if t 7 nil)) (quote nil))",
        \\(macroexpand-completely '(backquote ((unquote (when t 7)))))
    );
}

test "preexpansion makes standalone lambdas eager and keeps lexical scope" {
    try expectEval("((11 12) t)",
        \\(do
        \\  (defmacro %test-add (x) (list '+ x 10))
        \\  (let ((f (let ((offset 1))
        \\             (fn (x) (%test-add (+ offset x))))))
        \\    (let ((before (function-call-count #'%test-add)))
        \\      (list (list (call f 0) (call f 1))
        \\            (eq? before (function-call-count #'%test-add))))))
    );
}

test "preexpansion supports terminating recursive macro helpers" {
    try expectEval("(1 2 3 4)",
        \\(do
        \\  (defun %test-expand-list (xs)
        \\    (if (nil? xs) nil
        \\      (list 'cons (head xs) (%test-expand-list (tail xs)))))
        \\  (defmacro %test-list (&rest xs) (%test-expand-list xs))
        \\  (call (fn () (%test-list 1 2 3 4))))
    );
    try expectEval("(cons 1 (cons 2 (cons 3 nil)))",
        \\(do
        \\  (defmacro %test-recursive-list (&rest xs)
        \\    (if (nil? xs) nil
        \\      (list 'cons (head xs) (cons '%test-recursive-list (tail xs)))))
        \\  (macroexpand-completely '(%test-recursive-list 1 2 3)))
    );
}

test "preexpansion bounds branching recursive macros and leaves runtime forms" {
    try expectEval("(7 t nil)",
        \\(do
        \\  (defmacro %test-branch (x)
        \\    (list 'if x
        \\      (list 'list (list '%test-branch x) (list '%test-branch x)) 7))
        \\  (let ((before (function-call-count #'%test-branch)))
        \\    (let ((f (call-with-binding '*macroexpand-limit* 8
        \\               (%fn nil () (fn (x) (%test-branch x))))))
        \\      (list (call f nil)
        \\            (eq? 8 (- (function-call-count #'%test-branch) before))
        \\            *macroexpand-budget*))))
    );
}

test "preexpansion shares its budget with reentrant eager lambda expansion" {
    try expectEval("(t nil)",
        \\(do
        \\  (defmacro %test-nested-fn () (list 'fn nil (list '%test-nested-fn)))
        \\  (let ((before (function-call-count #'%test-nested-fn)))
        \\    (call-with-binding '*macroexpand-limit* 8
        \\      (%fn nil () (macroexpand-completely '(%test-nested-fn))))
        \\    (list (< (- (function-call-count #'%test-nested-fn) before) 9)
        \\          *macroexpand-budget*)))
    );
}

test "preexpansion bounds self-reproducing macros and can be disabled" {
    try expectEval("((%test-self 1) t)",
        \\(do
        \\  (defmacro %test-self (&rest args) (cons '%test-self args))
        \\  (list
        \\    (call-with-binding '*macroexpand-limit* 4
        \\      (%fn nil () (macroexpand-completely '(%test-self 1))))
        \\    (let ((form '(when t 1)))
        \\      (call-with-binding '*macroexpand-limit* 0
        \\        (%fn nil () (eq? form (macroexpand-completely form)))))))
    );
}

test "preexpansion budget unwinds on nonlocal exit" {
    try expectEval("(17 nil)",
        \\(do
        \\  (defmacro %test-expansion-exit () (send! 'expand-exit 17))
        \\  (list
        \\    (call-with-prompt 'expand-exit
        \\      (fn () (macroexpand-completely '(%test-expansion-exit)))
        \\      (fn (value continuation) value))
        \\    *macroexpand-budget*))
    );
}

test "effect sentinels do not intern symbols and preserve fallback values" {
    var heap = try newTestHeap();
    defer heap.deinit();
    try expectEvalHeap(&heap, "(prompt-tag-missing absent)",
        \\(handle (send! 'absent) (error (problem k) problem))
    );
    _ = try evalString(&heap,
        \\(defun %test-sentinels (n)
        \\  (if (eq? n 0) nil
        \\    (do
        \\      (send-or-invoke 'missing 1 (fn (v) v))
        \\      (send-to-or-invoke (get/cc) 'missing 2 (fn (v) v))
        \\      (call-with-prompt 'found
        \\        (fn () (send! 'found 3))
        \\        (fn (v k) (do (gc) v)))
        \\      (%test-sentinels (- n 1)))))
    );
    const before = try Wisp.length(&heap, try heap.get(.pkg, .sym, heap.keyPackage));
    try expectEvalHeap(&heap, "nil", "(%test-sentinels 100)");
    _ = try evalString(&heap, "(gc)");
    try expectEqual(before, try Wisp.length(&heap, try heap.get(.pkg, .sym, heap.keyPackage)));
    try expectEvalHeap(&heap, "(nil (1 . 2))",
        \\(list
        \\  (send-or-invoke 'missing nil (fn (v) (do (gc) v)))
        \\  (send-to-or-invoke (get/cc) 'missing (cons 1 2)
        \\    (fn (v) (do (gc) v))))
    );
}

test "preexpansion eliminates runtime router macro expansion" {
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try heap.load(@embedFile("lisp/repo-benchmarks.wisp"));
    try expectEvalHeap(&heap, "((\"alice\") not-found t t t)",
        \\(let ((handles (function-call-count #'handle))
        \\      (lambdas (function-call-count #'fn))
        \\      (backquotes (function-call-count #'backquote)))
        \\  (let ((hit (%benchmark-router-hit 100))
        \\        (miss (%benchmark-router-miss 100)))
        \\    (list hit miss
        \\      (eq? handles (function-call-count #'handle))
        \\      (eq? lambdas (function-call-count #'fn))
        \\      (eq? backquotes (function-call-count #'backquote)))))
    );
}

test "segmented prompts cross inner prompts and select the nearest matching tag" {
    try expectEval("(116 1113)",
        \\(list
        \\  (call-with-prompt 'outer
        \\    (fn ()
        \\      (+ 100 (call-with-prompt 'inner
        \\               (fn () (+ 10 (send! 'outer 3)))
        \\               (fn (v k) (+ 1000 (call k v))))))
        \\    (fn (v k) (call k (* v 2))))
        \\  (call-with-prompt 'same
        \\    (fn ()
        \\      (+ 100 (call-with-prompt 'same
        \\               (fn () (+ 10 (send! 'same 3)))
        \\               (fn (v k) (+ 1000 (call k v))))))
        \\    (fn (v k) 9999)))
    );
}

test "segmented LET and DO snapshots share lexical store but not control progress" {
    try expectEval("(pause (1 7 3 1) (1 9 3 2) 2)",
        \\(let ((saved nil) (store 0))
        \\  (let ((initial
        \\          (call-with-prompt 'save
        \\            (fn ()
        \\              (let ((a 1) (b (send! 'save 'pause)) (c 3))
        \\                (set! store (+ store 1))
        \\                (list a b c store)))
        \\            (fn (v k) (do (set! saved k) v)))))
        \\    (list initial (call saved 7) (call saved 9) store)))
    );
    try expectEval("(pause 7 8 2)",
        \\(let ((saved nil) (store 0))
        \\  (let ((initial
        \\          (call-with-prompt 'save
        \\            (fn ()
        \\              (do (send! 'save 'pause)
        \\                  (set! store (+ store 1))
        \\                  (+ store 6)))
        \\            (fn (v k) (do (set! saved k) v)))))
        \\    (list initial (call saved nil) (call saved nil) store)))
    );
}

test "segmented dynamic bindings snapshot captured values and update caller bindings" {
    try expectEval("(100 (11 20) 11 100)",
        \\(do
        \\  (defparameter *snapshot-binding* 100)
        \\  (let ((saved nil))
        \\    (let ((initial
        \\            (call-with-prompt 'save
        \\              (fn ()
        \\                (binding ((*snapshot-binding* 10))
        \\                  (send! 'save nil)
        \\                  (set! *snapshot-binding* (+ *snapshot-binding* 1))
        \\                  *snapshot-binding*))
        \\              (fn (v k) (do (set! saved k) *snapshot-binding*)))))
        \\      (list initial
        \\        (binding ((*snapshot-binding* 20))
        \\          (list (call saved nil) *snapshot-binding*))
        \\        (call saved nil) *snapshot-binding*))))
    );
    try expectEval("(pause (21 21) (31 31) 100)",
        \\(do
        \\  (defparameter *caller-binding* 100)
        \\  (let ((saved nil))
        \\    (let ((initial
        \\            (call-with-prompt 'save
        \\              (fn ()
        \\                (send! 'save 'pause)
        \\                (set! *caller-binding* (+ *caller-binding* 1))
        \\                *caller-binding*)
        \\              (fn (v k) (do (set! saved k) v)))))
        \\      (list initial
        \\        (binding ((*caller-binding* 20))
        \\          (list (call saved nil) *caller-binding*))
        \\        (binding ((*caller-binding* 30))
        \\          (list (call saved nil) *caller-binding*))
        \\        *caller-binding*))))
    );
}

test "segmented SEND-TO composes the suspended outer context without consuming it" {
    try expectEval("(missing 3117 112)",
        \\(let ((saved
        \\        (call-with-prompt 'park
        \\          (fn ()
        \\            (+ 100 (call-with-prompt 'fault
        \\                     (fn () (+ 10 (send! 'park nil)))
        \\                     (fn (v k) (+ 1000 (call k v))))))
        \\          (fn (v k) k))))
        \\  (list
        \\    (send-to-with-default! saved 'absent 1 'missing)
        \\    (+ 2000 (send-to-with-default! saved 'fault 7 'missing))
        \\    (apply saved '(2))))
    );
}

test "segmented capture preserves a resuming caller across another capture" {
    try expectEval("1107",
        \\(let ((first
        \\        (call-with-prompt 'park
        \\          (fn () (do (send! 'park nil) (send! 'outer nil)))
        \\          (fn (v k) k))))
        \\  (let ((second
        \\          (call-with-prompt 'outer
        \\            (fn () (+ 100 (call first nil)))
        \\            (fn (v k) k))))
        \\    (+ 1000 (call second 7))))
    );
}

test "segmented GET/CC is an immutable snapshot" {
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try evalString(&heap, "(defvar *getcc-snapshot* nil)");
    try expectEvalHeap(&heap, "7",
        \\(call-with-prompt 'park
        \\  (fn ()
        \\    (set! *getcc-snapshot* (get/cc))
        \\    (gc)
        \\    (send! 'park 7)
        \\    999)
        \\  (fn (v k) v))
    );
    var saved = try evalString(&heap, "*getcc-snapshot*");
    try heap.roots.append(heap.orb, &saved);
    defer _ = heap.roots.pop();
    for (0..2) |_| {
        var run = initRun(nil);
        var buf: [4096]u8 = undefined;
        var tmp = std.heap.BufferFirstAllocator.init(&buf, heap.orb);
        var step = Step{ .heap = &heap, .run = &run, .tmp = tmp.allocator() };
        try step.call(saved, try heap.cons(nil, nil), false);
        try expectEqual(@as(u32, 7), try evaluate(&heap, &run, 10_000));
    }
}

test "segmented images preserve captured contexts and suspended run meta" {
    var heap = try newTestHeap();
    defer heap.deinit();
    try expectEvalHeap(&heap, "parked",
        \\(do
        \\  (defparameter *image-binding* 5)
        \\  (defvar *image-continuation* nil)
        \\  (call-with-prompt 'park
        \\    (fn ()
        \\      (binding ((*image-binding* 10))
        \\        (call-with-prompt 'inner
        \\          (fn () (+ *image-binding* (send! 'park nil)))
        \\          (fn (v k) 999))))
        \\    (fn (v k) (do (set! *image-continuation* k) 'parked))))
    );
    var run = initRun(try Sexp.read(&heap,
        \\(call-with-prompt 'done
        \\  (%fn nil ()
        \\    (call-with-binding '*image-binding* 20
        \\      (%fn nil () (+ 1 2 3))))
        \\  (%fn nil (v k) 999))
    ));
    var steps: usize = 0;
    while (!(run.exp == 2 and run.way != top and run.meta != top)) : (steps += 1) {
        try std.testing.expect(steps < 1000);
        try once(&heap, &run);
    }
    const pin = try heap.newPin(try Continuation.snapshot(&heap, Continuation.Context.fromRun(run)));
    var runptr = try heap.new(.run, run);
    if (Heap.nursery != 0) {
        const era = heap.era;
        try heap.roots.append(heap.orb, &runptr);
        defer _ = heap.roots.pop();
        var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
        try step.collect(null);
        try expectEqual(era, heap.era);
    } else {
        var roots = [_]*u32{&runptr};
        try Tidy.gc(&heap, &roots);
    }
    const bytes = try heap.orb.alloc(u8, Tape.byteSize(&heap));
    defer heap.orb.free(bytes);
    _ = try Tape.writeToMemory(&heap, bytes);
    var clone = try Tape.loadFromMemory(std.testing.allocator, std.testing.io, bytes);
    defer clone.deinit();
    var restored = try clone.row(.run, runptr);
    const k = clone.pins.get(Wisp.Imm.from(pin).idx).?;
    try expectEqual(@as(u32, 6), try evaluate(&clone, &restored, 1000));
    try expectEqual(top, restored.meta);
    const args = try Continuation.view(&clone, k);
    try expectEqual(@as(u32, 1), (try clone.v32slice(args.acc))[0]);
    const binding = try Continuation.view(&clone, args.hop);
    try expectEqual(clone.kwd.BINDING, binding.fun);
    try expectEqual(@as(u32, 20), binding.arg);
    const prompt = try Continuation.view(&clone, binding.hop);
    try expectEqual(clone.kwd.PROMPT, prompt.fun);
    try expectEqual(top, prompt.hop);
    for ([_]u32{ 7, 9 }, [_]u32{ 11, 13 }) |input, expected| {
        var resumed = initRun(nil);
        var buf: [4096]u8 = undefined;
        var tmp = std.heap.BufferFirstAllocator.init(&buf, clone.orb);
        var step = Step{ .heap = &clone, .run = &resumed, .tmp = tmp.allocator() };
        try step.call(k, try clone.cons(input, nil), false);
        try expectEqual(expected, try evaluate(&clone, &resumed, 1000));
    }
    try expectEvalHeap(&clone, "(17 19 5)",
        \\(list (call *image-continuation* 7)
        \\      (call *image-continuation* 9) *image-binding*)
    );
}

test "segmented debugger stepping survives binding updates and collection" {
    var heap = try newTestHeap();
    defer heap.deinit();
    _ = try evalString(&heap, "(defparameter *step-binding* 0)");
    var run = initRun(try Sexp.read(&heap,
        \\(binding ((*step-binding* 10))
        \\  (+ 1 (do (set! *step-binding* 11) (gc) 2) 3))
    ));
    const plus = try heap.get(.sym, .fun, try heap.intern("+", heap.base));
    var steps: usize = 0;
    while (!(tagOf(run.exp) == .duo and
        try heap.get(.duo, .car, run.exp) == heap.kwd.DO and
        run.way != top and run.meta != top and
        try heap.get(.ktx, .fun, run.way) == plus)) : (steps += 1)
    {
        try std.testing.expect(steps < 10_000);
        try once(&heap, &run);
    }
    try stepOver(&heap, &run, 10_000);
    try expectEqual(@as(u32, 3), run.exp);
    const binding = (try Continuation.findBinding(&heap, run.meta, try heap.intern("*STEP-BINDING*", heap.base))).?;
    try expectEqual(@as(u32, 11), try Continuation.value(&heap, binding));
    try stepOut(&heap, &run, 10_000);
    try expectEqual(@as(u32, 6), run.val);
    try expectEqual(heap.kwd.DO, try heap.get(.ktx, .fun, run.way));
    try stepOut(&heap, &run, 10_000);
    try expectEqual(top, run.way);
    try std.testing.expect(run.meta != top);
    try stepOut(&heap, &run, 10_000);
    try expectEqual(top, run.meta);
    try expectEqual(@as(u32, 6), run.val);
}
