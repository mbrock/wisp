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

const Disk = @import("./disk.zig");
const File = @import("./file.zig");
const Jets = @import("./jets.zig");
const Sexp = @import("./sexp.zig");
const Step = @import("./step.zig");
const Tape = @import("./tape.zig");
const Continuation = @import("./continuation.zig");

const Heap = Wisp.Heap;
const Rest = Jets.Rest;

const t = Wisp.t;
const nil = Wisp.nil;
const nah = Wisp.nah;
const top = Wisp.top;
const tagOf = Wisp.tagOf;

fn wordint(x: u32) !i31 {
    if (tagOf(x) != .int) return Wisp.Oof.Err;
    return @bitCast(@as(u31, @intCast(x)));
}

fn intword(x: i31) u32 {
    return @intCast(@as(u31, @bitCast(x)));
}

pub fn @"<"(step: *Step, x: u32, y: u32) anyerror!void {
    if ((try wordint(x)) < (try wordint(y)))
        step.give(.val, t)
    else
        step.give(.val, nil);
}

pub fn @">"(step: *Step, x: u32, y: u32) anyerror!void {
    if ((try wordint(x)) > (try wordint(y)))
        step.give(.val, t)
    else
        step.give(.val, nil);
}

pub fn @"+"(step: *Step, xs: []u32) anyerror!void {
    var result: i31 = 0;
    for (xs) |x| {
        const tuple = @addWithOverflow(result, try wordint(x));
        result = tuple[0];
        if (tuple[1] != 0) {
            return step.fail(&[_]u32{step.heap.kwd.@"FIXNUM-OVERFLOW"});
        }
    }

    step.give(.val, intword(result));
}

pub fn @"*"(step: *Step, xs: []u32) anyerror!void {
    var result: i31 = 1;
    for (xs) |x| {
        const tuple = @mulWithOverflow(result, try wordint(x));
        result = tuple[0];
        if (tuple[1] != 0) {
            return step.fail(&[_]u32{step.heap.kwd.@"FIXNUM-OVERFLOW"});
        }
    }

    step.give(.val, intword(result));
}

pub fn @"/"(step: *Step, xs: []u32) anyerror!void {
    if (xs.len == 0) return step.fail(&.{ step.heap.kwd.@"PROGRAM-ERROR", step.heap.kwd.@"INVALID-ARGUMENT-COUNT" });
    if (xs.len == 1) {
        var xs2 = [_]u32{ 1, xs[0] };
        return @"/"(step, &xs2);
    } else {
        var result: i31 = try wordint(xs[0]);
        for (xs[1..xs.len]) |x| {
            result = std.math.divFloor(i31, result, try wordint(x)) catch {
                return step.fail(&[_]u32{
                    step.heap.kwd.@"BAD-FIXNUM-DIVISION",
                    intword(result),
                    x,
                });
            };
        }

        step.give(.val, intword(result));
    }
}

pub fn MOD(step: *Step, x: u32, y: u32) anyerror!void {
    const xx = try wordint(x);
    const yy = try wordint(y);
    if (yy > 0) {
        step.give(.val, intword(@mod(xx, yy)));
    } else {
        return step.fail(&.{ step.heap.kwd.@"BAD-MODULO", y });
    }
}

pub fn @"-"(step: *Step, a: u32, xs: []u32) anyerror!void {
    var result: i31 = try wordint(a);
    if (xs.len == 0) {
        if (result == std.math.minInt(i31)) return step.fail(&.{step.heap.kwd.@"FIXNUM-OVERFLOW"});
        result = -result;
    }
    for (xs) |x| {
        const tuple = @subWithOverflow(result, try wordint(x));
        result = tuple[0];
        if (tuple[1] != 0) {
            return step.fail(&[_]u32{step.heap.kwd.@"FIXNUM-OVERFLOW"});
        }
    }

    step.give(.val, intword(result));
}

pub fn CONS(step: *Step, car: u32, cdr: u32) anyerror!void {
    step.give(.val, try step.heap.cons(car, cdr));
}

pub fn HEAD(step: *Step, x: u32) anyerror!void {
    if (x != nil and tagOf(x) != .duo) return step.failTypeMismatch(x, step.heap.kwd.CONS);
    step.give(.val, if (x == nil) nil else try step.heap.get(.duo, .car, x));
}

pub fn TAIL(step: *Step, x: u32) anyerror!void {
    if (x != nil and tagOf(x) != .duo) return step.failTypeMismatch(x, step.heap.kwd.CONS);
    step.give(.val, if (x == nil) nil else try step.heap.get(.duo, .cdr, x));
}

pub fn @"SYMBOL-FUNCTION"(step: *Step, sym: u32) anyerror!void {
    if (tagOf(sym) == .sys)
        step.give(.val, nil)
    else
        step.give(.val, try step.heap.get(.sym, .fun, sym));
}

pub fn @"SET-SYMBOL-FUNCTION!"(
    step: *Step,
    sym: u32,
    fun: u32,
) anyerror!void {
    try step.heap.set(.sym, .fun, sym, fun);

    if (tagOf(fun) == .fun) {
        try step.heap.set(.fun, .sym, fun, sym);
    } else if (tagOf(fun) == .mac) {
        try step.heap.set(.mac, .sym, fun, sym);
    }

    step.give(.val, fun);
}

pub fn @"SET-SYMBOL-VALUE!"(
    step: *Step,
    sym: u32,
    val: u32,
) anyerror!void {
    try step.heap.set(.sym, .val, sym, val);
    step.give(.val, val);
}

pub fn @"SET-SYMBOL-DYNAMIC!"(
    step: *Step,
    sym: u32,
    dyn: u32,
) anyerror!void {
    try step.heap.set(.sym, .dyn, sym, dyn);
    step.give(.val, dyn);
}

pub fn @"FUNCTION-NAME"(step: *Step, fun: u32) anyerror!void {
    step.give(.val, switch (tagOf(fun)) {
        .fun => try step.heap.get(.fun, .sym, fun),
        .mac => try step.heap.get(.mac, .sym, fun),
        .jet => try step.heap.intern(Jets.jets[Wisp.Imm.from(fun).idx].txt, step.heap.base),
        else => nil,
    });
}

pub fn @"SET-FUNCTION-NAME!"(
    step: *Step,
    fun: u32,
    sym: u32,
) anyerror!void {
    switch (tagOf(fun)) {
        .fun => try step.heap.set(.fun, .sym, fun, sym),
        .mac => try step.heap.set(.mac, .sym, fun, sym),
        else => try step.fail(&.{
            step.heap.kwd.@"PROGRAM-ERROR",
            step.heap.kwd.@"TYPE-MISMATCH",
            fun,
        }),
    }
}

pub fn LIST(step: *Step, xs: []u32) anyerror!void {
    var cur = nil;
    var i = xs.len;

    while (i > 0) : (i -= 1) {
        cur = try step.heap.cons(xs[i - 1], cur);
    }

    step.give(.val, cur);
}

pub fn @"EQ?"(step: *Step, x: u32, y: u32) anyerror!void {
    step.give(.val, if (x == y) t else nil);
}

pub fn PRINT(step: *Step, x: u32) anyerror!void {
    var stdout_buf: [4096]u8 = undefined;
    var stdout_writer = std.Io.File.stdout().writer(step.heap.cap, &stdout_buf);
    const stdout = &stdout_writer.interface;
    const pretty = try Sexp.prettyPrint(step.heap, x, 78);
    defer step.heap.orb.free(pretty);
    try stdout.print("{s}\n", .{pretty});
    try stdout.flush();
    step.give(.val, x);
}

pub fn @"PRINT-TO-STRING"(step: *Step, x: u32) anyerror!void {
    const pretty = try Sexp.prettyPrint(step.heap, x, 78);
    defer step.heap.orb.free(pretty);
    step.give(.val, try step.heap.newv08(pretty));
}

pub fn @"BYTE-SIZE"(step: *Step, v08: u32) anyerror!void {
    step.give(.val, intword(@intCast((try step.heap.v08slice(v08)).len)));
}

pub fn @"TYPE-OF"(step: *Step, x: u32) anyerror!void {
    const kwd = step.heap.kwd;

    if (x == nil) {
        step.give(.val, kwd.NULL);
    } else if (x == t) {
        step.give(.val, kwd.BOOLEAN);
    } else {
        step.give(.val, switch (tagOf(x)) {
            .int => kwd.INTEGER,
            .chr => kwd.CHARACTER,
            .duo => kwd.CONS,
            .sym => kwd.SYMBOL,
            .fun => kwd.FUNCTION,
            .mac => kwd.MACRO,
            .jet => kwd.FUNCTION,
            .v32 => kwd.VECTOR,
            .v08 => kwd.STRING,
            .pkg => kwd.PACKAGE,
            .ktx => kwd.CONTINUATION,
            .run => kwd.EVALUATOR,
            .ext => kwd.EXTERNAL,
            .pin => kwd.PIN,
            .sys => unreachable,
        });
    }
}

pub fn @"GET/CC"(step: *Step) anyerror!void {
    step.give(.val, try Continuation.snapshot(step.heap, Continuation.Context.fromRun(step.run.*)));
}

pub fn SAVE(step: *Step) anyerror!void {
    const key = try step.heap.genkey();
    const name = try step.heap.symstrslice(key);

    step.give(.val, key);
    try Tape.save(step.heap, name);
}

pub fn CALL(
    step: *Step,
    function: u32,
    arguments: Rest,
) anyerror!void {
    try step.call(
        function,
        arguments.arg,
        false,
    );
}

pub fn APPLY(
    step: *Step,
    function: u32,
    list: u32,
) anyerror!void {
    try step.call(function, list, false);
}

pub fn WTF(step: *Step, wtf: u32) anyerror!void {
    Step.wtf = wtf != nil;
    step.give(.val, wtf);
}

pub fn LOAD(step: *Step, src: u32) anyerror!void {
    const path = try step.heap.v08slice(src);

    const code = try Disk.readFileAlloc(step.heap.cap, step.heap.orb, path);
    defer step.heap.orb.free(code);

    var forms = try Sexp.readMany(step.heap, code);
    defer forms.deinit(step.heap.orb);

    for (forms.items) |form| {
        var run = Step.initRun(form);
        try Sexp.warn("loading", step.heap, form);
        if (Step.evaluate(step.heap, &run, 1_000)) |_| {} else |err| {
            try Sexp.warn("failed", step.heap, form);
            try Sexp.warn("condition", step.heap, run.err);
            try Sexp.warn("context", step.heap, run.way);
            step.run.err = run.err;
            return err;
        }
    }

    step.give(.val, t);
}

pub fn ENV(step: *Step) anyerror!void {
    step.give(.val, step.run.env);
}

pub fn RUN(step: *Step, exp: u32) anyerror!void {
    const run = Wisp.Row(.run){
        .way = top,
        .meta = top,
        .env = step.run.env,
        .err = nil,
        .val = nah,
        .exp = exp,
    };

    step.give(.val, try step.heap.new(.run, run));
}

pub fn @"STEP!"(step: *Step, runptr: u32) anyerror!void {
    _ = try Step.advance(step.heap, runptr, null);
    step.give(.val, nil);
}

pub fn CODE(step: *Step, fun: u32) anyerror!void {
    return switch (tagOf(fun)) {
        .fun => step.give(.val, try step.heap.get(.fun, .exp, fun)),
        .mac => step.give(.val, try step.heap.get(.mac, .exp, fun)),
        .jet => step.give(.val, nil),
        else => step.fail(&[_]u32{step.heap.kwd.@"PROGRAM-ERROR"}),
    };
}

pub fn @"FUNCTION-CALL-COUNT"(step: *Step, fun: u32) anyerror!void {
    return switch (tagOf(fun)) {
        .fun => step.give(.val, try step.heap.get(.fun, .cnt, fun)),
        .mac => step.give(.val, try step.heap.get(.mac, .cnt, fun)),
        .jet => step.give(.val, 0),
        else => step.fail(&[_]u32{step.heap.kwd.@"PROGRAM-ERROR"}),
    };
}

pub fn @"SET-CODE!"(step: *Step, fun: u32, exp: u32) anyerror!void {
    switch (tagOf(fun)) {
        .fun => try step.heap.set(.fun, .exp, fun, exp),
        .mac => try step.heap.set(.mac, .exp, fun, exp),
        else => try step.fail(&[_]u32{step.heap.kwd.@"PROGRAM-ERROR"}),
    }

    step.give(.val, fun);
}

fn checkIndex(step: *Step, vec: u32, idx: u32) !void {
    if (tagOf(vec) != .v32) return step.failTypeMismatch(vec, step.heap.kwd.VECTOR);
    if (tagOf(idx) != .int) return step.failTypeMismatch(idx, step.heap.kwd.INTEGER);
    if (idx >= try step.heap.get(.v32, .len, vec)) return step.fail(&.{ step.heap.kwd.@"BOUNDS-ERROR", vec, idx });
}

pub fn @"VECTOR-GET"(step: *Step, vec: u32, idx: u32) anyerror!void {
    try checkIndex(step, vec, idx);
    step.give(.val, (try step.heap.v32view(vec))[idx]);
}

pub fn @"VECTOR-SET!"(step: *Step, vec: u32, idx: u32, val: u32) anyerror!void {
    try checkIndex(step, vec, idx);
    (try step.heap.v32slice(vec))[idx] = val;
    step.give(.val, val);
}

pub fn @"GENKEY!"(step: *Step) anyerror!void {
    step.give(.val, try step.heap.genkey());
}

pub fn @"FRESH-SYMBOL!"(step: *Step) anyerror!void {
    step.give(.val, try step.heap.genkey());
}

pub fn @"KEY?"(step: *Step, val: u32) anyerror!void {
    switch (tagOf(val)) {
        .sym => {
            const pkg = try step.heap.get(.sym, .pkg, val);
            step.give(
                .val,
                if (pkg == step.heap.keyPackage) t else nil,
            );
        },

        else => step.give(.val, nil),
    }
}

pub fn PROGNIFY(step: *Step, arg: u32) anyerror!void {
    // () => ()
    // (foo bar) => (progn foo bar)
    // (foo) => foo
    // ((foo)) => (foo)
    if ((try Wisp.length(step.heap, arg)) > 1) {
        step.give(.val, try step.heap.cons(step.heap.kwd.DO, arg));
    } else if (arg == nil) {
        step.give(.val, nil);
    } else {
        step.give(.val, try step.heap.get(.duo, .car, arg));
    }
}

/// This is a continuation control operator.  It invokes a thunk
/// in the context of a new prompt with the given tag and
/// handler function.
pub fn @"CALL-WITH-PROMPT"(
    step: *Step,
    TAG: u32,
    THUNK: u32,
    HANDLER: u32,
) anyerror!void {
    step.run.meta = try Continuation.boundary(step.heap, step.run.*, step.heap.kwd.PROMPT, TAG, HANDLER);
    step.run.way = top;

    try step.call(THUNK, nil, false);
}

pub fn @"CALL-WITH-BINDING"(
    step: *Step,
    SYMBOL: u32,
    VALUE: u32,
    THUNK: u32,
) anyerror!void {
    step.run.meta = try Continuation.boundary(step.heap, step.run.*, step.heap.kwd.BINDING, SYMBOL, VALUE);
    step.run.way = top;

    try step.call(THUNK, nil, false);
}

pub fn @"SEND-TO-WITH-DEFAULT!"(
    step: *Step,
    CONTINUATION: u32,
    TAG: u32,
    VALUE: u32,
    DEFAULT: u32,
) anyerror!void {
    if (try Continuation.capture(
        step.heap,
        try Continuation.context(step.heap, CONTINUATION),
        TAG,
    )) |result| {
        const args = try Wisp.list(
            step.heap,
            &[_]u32{ VALUE, try Continuation.snapshot(step.heap, result.inside) },
        );
        (try Continuation.compose(step.heap, result.outside, step.run.*)).install(step.run);
        return step.call(result.handler, args, false);
    } else {
        if (DEFAULT == Wisp.nah) {
            try step.fail(&.{
                step.heap.kwd.@"UNHANDLED-ERROR",
                TAG,
                VALUE,
            });
        } else {
            step.give(.val, DEFAULT);
        }
    }
}

/// This is a continuation control operator.
pub fn @"SEND-WITH-DEFAULT!"(
    step: *Step,
    TAG: u32,
    VALUE: u32,
    DEFAULT: u32,
) anyerror!void {
    // Search only dynamic boundaries, sharing ordinary segments.
    // The matching prompt is excluded from the capture; deep
    // handlers explicitly reinstall it when resuming.
    //   𝐸₁[call-with-prompt 𝐸₂[send 𝑣] 𝑒] ⟶ 𝐸₁[𝑒 𝑣 (λ𝑥. 𝐸₂[𝑥])]
    if (try Continuation.capture(
        step.heap,
        Continuation.Context.fromRun(step.run.*),
        TAG,
    )) |result| {
        const args = try Wisp.list(
            step.heap,
            &[_]u32{ VALUE, try Continuation.snapshot(step.heap, result.inside) },
        );
        result.outside.install(step.run);
        return step.call(result.handler, args, false);
    } else {
        if (DEFAULT == Wisp.nah) {
            try step.fail(&.{
                step.heap.kwd.@"UNHANDLED-ERROR",
                TAG,
                VALUE,
            });
        } else {
            step.give(.val, DEFAULT);
        }
    }
}

pub fn @"%SET!"(step: *Step, sym: u32, val: u32) anyerror!void {
    var cur = step.run.env;
    while (cur != nil) {
        const curduo = try step.heap.row(.duo, cur);
        var v32 = try step.heap.v32slice(curduo.car);
        var i: usize = 0;
        while (i < v32.len) : (i += 2) {
            if (v32[i] == sym) {
                v32[i + 1] = val;
                return step.give(.val, val);
            }
        }
        cur = curduo.cdr;
    }

    if ((try step.heap.get(.sym, .dyn, sym)) != nil) {
        if (try step.findDynamicBinding(sym)) |ktx| {
            step.run.meta = try Continuation.setBinding(step.heap, step.run.meta, ktx, val);
            return step.give(.val, val);
        }
    }

    switch (try step.heap.get(.sym, .val, sym)) {
        nah => {
            const err = [2]u32{
                step.heap.kwd.@"UNBOUND-VARIABLE",
                sym,
            };
            step.run.err = try step.heap.newv32(&err);
            return Wisp.Oof.Err;
        },
        else => {
            try step.heap.set(.sym, .val, sym, val);
            step.give(.val, val);
        },
    }
}

pub fn @"KTX-HOP"(step: *Step, ktx: u32) anyerror!void {
    const hop = (try Continuation.view(step.heap, ktx)).hop;
    step.give(.val, hop);
}

pub fn @"KTX-FUN"(step: *Step, ktx: u32) anyerror!void {
    const fun = (try Continuation.view(step.heap, ktx)).fun;
    step.give(.val, fun);
}

pub fn @"KTX-ENV"(step: *Step, ktx: u32) anyerror!void {
    const env = (try Continuation.view(step.heap, ktx)).env;
    step.give(.val, env);
}

pub fn @"KTX-ACC"(step: *Step, ktx: u32) anyerror!void {
    const acc = (try Continuation.view(step.heap, ktx)).acc;
    step.give(.val, acc);
}

pub fn @"KTX-ARG"(step: *Step, ktx: u32) anyerror!void {
    const arg = (try Continuation.view(step.heap, ktx)).arg;
    step.give(.val, arg);
}

pub fn @"KTX-POS"(step: *Step, ktx: u32) anyerror!void {
    const acc = (try Continuation.view(step.heap, ktx)).acc;
    const pos = if (tagOf(acc) == .v32)
        (try step.heap.v32view(acc))[0]
    else
        0;
    step.give(.val, pos);
}

pub fn @"TOP?"(step: *Step, ktx: u32) anyerror!void {
    step.give(.val, if (ktx == top) t else nil);
}

pub fn @"READ-LINE"(step: *Step) anyerror!void {
    var stdin_buf: [4096]u8 = undefined;
    var stdin_reader = std.Io.File.stdin().reader(step.heap.cap, &stdin_buf);
    const stdin = &stdin_reader.interface;

    if (try File.readLine(step.heap.orb, stdin)) |line| {
        defer step.heap.orb.free(line);
        step.give(.val, try step.heap.newv08(line));
    } else {
        step.give(.val, nil);
    }
}

pub fn @"READ-FROM-STDIN"(step: *Step) anyerror!void {
    var stdin_buf: [4096]u8 = undefined;
    var stdin_reader = std.Io.File.stdin().reader(step.heap.cap, &stdin_buf);
    const stdin = &stdin_reader.interface;

    if (try Sexp.readValueFromStream(step.heap, stdin)) |val| {
        step.give(.val, try step.heap.cons(val, nil));
    } else {
        step.give(.val, nil);
    }
}

pub fn @"READ-FROM-STRING"(step: *Step, v08: u32) anyerror!void {
    step.give(.val, try Sexp.read(step.heap, try step.heap.v08slice(v08)));
}

pub fn @"READ-MANY-FROM-STRING"(step: *Step, v08: u32) anyerror!void {
    var list = try Sexp.readMany(step.heap, try step.heap.v08slice(v08));
    defer list.deinit(step.heap.orb);
    step.give(.val, try Wisp.list(step.heap, list.items));
}

pub fn @"READ-BYTES"(step: *Step, n: u32) anyerror!void {
    const buffer = try step.heap.orb.alloc(u8, n);
    defer step.heap.orb.free(buffer);

    var stdin_buf: [4096]u8 = undefined;
    var stdin_reader = std.Io.File.stdin().reader(step.heap.cap, &stdin_buf);
    const stdin = &stdin_reader.interface;

    try stdin.readSliceAll(buffer);

    step.give(.val, try step.heap.newv08(buffer));
}

pub fn WRITE(step: *Step, v08s: []u32) anyerror!void {
    var stdout_buf: [4096]u8 = undefined;
    var stdout_writer = std.Io.File.stdout().writer(step.heap.cap, &stdout_buf);
    const stdout = &stdout_writer.interface;

    for (v08s) |v08| {
        const bytes = try step.heap.v08slice(v08);
        try stdout.writeAll(bytes);
    }
    try stdout.flush();
    step.give(.val, nil);
}

pub fn @"WRITE-ERROR"(step: *Step, v08s: []u32) anyerror!void {
    var stderr_buf: [4096]u8 = undefined;
    var stderr_writer = std.Io.File.stderr().writer(step.heap.cap, &stderr_buf);
    const stderr = &stderr_writer.interface;

    for (v08s) |v08| {
        const bytes = try step.heap.v08slice(v08);
        try stderr.writeAll(bytes);
    }
    try stderr.flush();
    step.give(.val, nil);
}

pub fn EVAL(step: *Step, exp: u32) anyerror!void {
    // Public source evaluation has no implicit caller locals,
    // but keeps the caller's dynamic context and continuation.
    step.run.env = nil;
    step.run.exp = exp;
    step.run.val = nah;
}

pub fn @"COMPOSE-CONTINUATION"(step: *Step, ktx: u32) anyerror!void {
    step.give(.val, try Continuation.snapshot(step.heap, try step.composeContinuation(ktx)));
}

pub fn @"RUN-WAY"(step: *Step, run: u32) anyerror!void {
    step.give(.val, try Continuation.snapshot(step.heap, Continuation.Context.fromRun(try step.heap.row(.run, run))));
}

pub fn @"RUN-EXP"(step: *Step, run: u32) anyerror!void {
    const row = try step.heap.row(.run, run);

    const duo = if (row.exp == nah)
        try step.heap.cons(step.heap.kwd.VAL, row.val)
    else
        try step.heap.cons(step.heap.kwd.EXP, row.exp);

    step.give(.val, duo);
}

pub fn @"RUN-VAL"(step: *Step, run: u32) anyerror!void {
    step.give(.val, try step.heap.get(.run, .val, run));
}

pub fn @"RUN-ERR"(step: *Step, run: u32) anyerror!void {
    step.give(.val, try step.heap.get(.run, .err, run));
}

pub fn @"MACROEXPAND-1"(step: *Step, code: u32) anyerror!void {
    if (Wisp.tagOf(code) == .duo) {
        const duo = try step.heap.row(.duo, code);
        if (Wisp.tagOf(duo.car) == .sym) {
            const fun = try step.heap.get(.sym, .fun, duo.car);
            if (Wisp.tagOf(fun) == .mac) {
                try step.call(fun, duo.cdr, false);
                return;
            }
        }
    }

    step.give(.val, code);
}

pub fn @"PACKAGE-SYMBOLS"(step: *Step, pkg: u32) anyerror!void {
    step.give(.val, try step.heap.get(.pkg, .sym, pkg));
}

pub fn PACKAGES(step: *Step) anyerror!void {
    var packages = nil;
    for (step.heap.pkgmap.values()) |pkg| {
        packages = try step.heap.cons(pkg, packages);
    }
    step.give(.val, packages);
}

pub fn @"FIND-PACKAGE"(step: *Step, name: u32) anyerror!void {
    const bytes = try step.heap.v08slice(name);
    if (step.heap.pkgmap.get(bytes)) |pkg| {
        step.give(.val, pkg);
    } else {
        step.give(.val, nil);
    }
}

pub fn @"JET?"(step: *Step, fun: u32) anyerror!void {
    step.give(.val, if (Wisp.tagOf(fun) == .jet) t else nil);
}

pub fn @"JET-CTL?"(step: *Step, fun: u32) anyerror!void {
    step.give(.val, if (Wisp.tagOf(fun) == .jet and Jets.jets[Wisp.Imm.from(fun).idx].ilk == .ctl) t else nil);
}

pub fn GC(step: *Step) anyerror!void {
    step.heap.please_tidy = true;
    step.give(.val, nil);
}

pub fn VECTOR(step: *Step, xs: []u32) anyerror!void {
    step.give(.val, try step.heap.newv32(xs));
}

pub fn @"SET-HEAD!"(step: *Step, duo: u32, val: u32) anyerror!void {
    if (tagOf(duo) != .duo) return step.failTypeMismatch(duo, step.heap.kwd.CONS);
    try step.heap.set(.duo, .car, duo, val);
    step.give(.val, duo);
}

pub fn @"SET-TAIL!"(step: *Step, duo: u32, val: u32) anyerror!void {
    if (tagOf(duo) != .duo) return step.failTypeMismatch(duo, step.heap.kwd.CONS);
    try step.heap.set(.duo, .cdr, duo, val);
    step.give(.val, duo);
}

pub fn @"PACKAGE-NAME"(step: *Step, pkg: u32) anyerror!void {
    step.give(.val, try step.heap.get(.pkg, .nam, pkg));
}

pub fn @"SYMBOL?"(step: *Step, sym: u32) anyerror!void {
    step.give(
        .val,
        if (sym == nil or sym == t or tagOf(sym) == .sym) t else nil,
    );
}

pub fn @"SYMBOL-PACKAGE"(step: *Step, sym: u32) anyerror!void {
    step.give(
        .val,
        if (sym == nil or sym == t)
            step.heap.base
        else
            try step.heap.get(.sym, .pkg, sym),
    );
}

pub fn @"SYMBOL-NAME"(step: *Step, sym: u32) anyerror!void {
    step.give(
        .val,
        if (sym == nil)
            step.heap.commonStrings.NIL
        else if (sym == t)
            step.heap.commonStrings.T
        else
            try step.heap.get(.sym, .str, sym),
    );
}

pub fn DEBUGGER(step: *Step) anyerror!void {
    @breakpoint();
    step.give(.val, nil);
}

pub fn @"STRING-LENGTH"(step: *Step, v08: u32) anyerror!void {
    if (tagOf(v08) != .v08) return step.failTypeMismatch(v08, step.heap.kwd.STRING);
    step.give(.val, try step.heap.get(.v08, .len, v08));
}

pub fn @"STRING-EQUAL?"(step: *Step, s1: u32, s2: u32) anyerror!void {
    if (tagOf(s1) != .v08)
        return step.failTypeMismatch(s1, step.heap.kwd.STRING);

    if (tagOf(s2) != .v08)
        return step.failTypeMismatch(s2, step.heap.kwd.STRING);

    const s1b = try step.heap.v08slice(s1);
    const s2b = try step.heap.v08slice(s2);

    step.give(.val, if (std.mem.eql(u8, s1b, s2b)) t else nil);
}

pub fn @"STRING-APPEND"(step: *Step, rest: []u32) anyerror!void {
    var len: usize = 0;
    for (rest) |x| {
        if (tagOf(x) != .v08) return step.failTypeMismatch(x, step.heap.kwd.STRING);
        len += try step.heap.get(.v08, .len, x);
        if (len > std.math.maxInt(i31)) return step.fail(&.{step.heap.kwd.@"FIXNUM-OVERFLOW"});
    }
    const result = try step.heap.allocv08(len);
    var offset: usize = 0;
    for (rest) |x| {
        const piece = try step.heap.v08slice(x);
        @memcpy(result.bytes[offset..][0..piece.len], piece);
        offset += piece.len;
    }
    step.give(.val, result.ptr);
}

pub fn @"STRING-SEARCH"(
    step: *Step,
    strptr: u32,
    subptr: u32,
    rest: []u32,
) anyerror!void {
    if (rest.len > 1) return step.fail(&.{ step.heap.kwd.@"PROGRAM-ERROR", step.heap.kwd.@"INVALID-ARGUMENT-COUNT" });
    if (tagOf(strptr) != .v08) return step.failTypeMismatch(strptr, step.heap.kwd.STRING);
    if (tagOf(subptr) != .v08) return step.failTypeMismatch(subptr, step.heap.kwd.STRING);
    const start = if (rest.len == 0) 0 else try wordint(rest[0]);
    const str = try step.heap.v08slice(strptr);
    const sub = try step.heap.v08slice(subptr);
    if (start < 0 or start > str.len) return step.fail(&.{ step.heap.kwd.@"BOUNDS-ERROR", strptr, rest[0] });

    if (std.mem.findPos(u8, str, @intCast(start), sub)) |i| {
        step.give(.val, intword(@intCast(i)));
    } else {
        step.give(.val, nil);
    }
}

pub fn @"STRING-SLICE"(
    step: *Step,
    strptr: u32,
    iw: u32,
    jw: u32,
) anyerror!void {
    if (tagOf(strptr) != .v08) return step.failTypeMismatch(strptr, step.heap.kwd.STRING);
    const len = try step.heap.get(.v08, .len, strptr);
    const i = try wordint(iw);
    const j = try wordint(jw);

    if (i < 0 or j < i or j > len) {
        return step.fail(&.{
            step.heap.kwd.@"BOUNDS-ERROR",
            strptr,
            iw,
            jw,
            intword(@intCast(len)),
        });
    }

    // Growing the byte pool invalidates slices borrowed from it.
    const result = try step.heap.allocv08(@intCast(j - i));
    const str = try step.heap.v08slice(strptr);
    @memcpy(result.bytes, str[@intCast(i)..@intCast(j)]);
    step.give(.val, result.ptr);
}

pub fn @"STRING-TO-UPPERCASE"(
    step: *Step,
    v08ptr: u32,
) anyerror!void {
    const str = try step.heap.v08slice(v08ptr);
    const upper = try step.heap.orb.alloc(u8, str.len);
    defer step.heap.orb.free(upper);
    for (str, 0..) |c, i| {
        upper[i] = std.ascii.toUpper(c);
    }
    step.give(.val, try step.heap.newv08(upper));
}

pub fn @"VECTOR-APPEND"(step: *Step, rest: []u32) anyerror!void {
    var result: std.ArrayList(u32) = .empty;
    defer result.deinit(step.heap.orb);

    for (rest) |x| {
        const piece = try step.heap.v32view(x);
        try result.appendSlice(step.heap.orb, piece);
    }

    step.give(.val, try step.heap.newv32(result.items));
}

pub fn @"VECTOR-LENGTH"(step: *Step, v32: u32) anyerror!void {
    step.give(.val, try step.heap.get(.v32, .len, v32));
}

pub fn @"MAKE-PINNED-VALUE"(step: *Step, val: u32) anyerror!void {
    step.give(.val, try step.heap.newPin(val));
}

pub fn @"RELEASE-PINNED-VALUE!"(
    step: *Step,
    pin: u32,
) anyerror!void {
    if (tagOf(pin) != .pin)
        return step.failTypeMismatch(pin, step.heap.kwd.PIN);
    step.heap.releasePin(pin);
    step.give(.val, nil);
}

pub fn @"VECTOR-FROM-LIST"(step: *Step, list: u32) anyerror!void {
    const len = try Wisp.length(step.heap, list);
    const buf = try step.heap.orb.alloc(u32, len);
    defer step.heap.orb.free(buf);
    try Wisp.listItemsIntoSlice(step.heap, list, buf);
    step.give(.val, try step.heap.newv32(buf));
}

pub fn INTERN(step: *Step, v08: u32, pkg: u32) anyerror!void {
    if (tagOf(v08) != .v08) return step.failTypeMismatch(v08, step.heap.kwd.STRING);
    if (tagOf(pkg) != .pkg) return step.failTypeMismatch(pkg, step.heap.kwd.PACKAGE);
    // Creating a new symbol copies its name into this same byte pool.
    // Reserve that space before borrowing the input string.
    const length = try step.heap.get(.v08, .len, v08);
    try step.heap.v08.ensureUnusedCapacity(step.heap.orb, length);
    const str = try step.heap.v08slice(v08);
    step.give(.val, try step.heap.intern(str, pkg));
}

test "interning a generated name at the end of the string pool" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();
    var run = Step.initRun(nil);
    var step = Step{ .heap = &heap, .run = &run, .tmp = heap.orb };
    const name = "ENGINE-DATA-RESUME";
    const input = try heap.newv08(name);
    const padding = try heap.allocv08(heap.v08.capacity - heap.v08.items.len);
    @memset(padding.bytes, 0);
    try INTERN(&step, input, heap.base);
    try std.testing.expectEqualStrings(name, try heap.symstrslice(run.val));
    try std.testing.expectEqual(run.val, try heap.intern(name, heap.base));
}

pub fn @"%DEFPACKAGE"(step: *Step, pkgstr: u32) anyerror!void {
    step.give(.val, try step.heap.defpackage(pkgstr, nil));
}

pub fn @"PACKAGE-USES"(step: *Step, pkg: u32) anyerror!void {
    step.give(.val, try step.heap.get(.pkg, .use, pkg));
}

pub fn @"PACKAGE-SET-USES!"(step: *Step, pkg: u32, use: u32) anyerror!void {
    try step.heap.set(.pkg, .use, pkg, use);
    step.give(.val, pkg);
}

pub fn @"READ-FROM-STRING-STREAM!"(step: *Step, stream: u32) anyerror!void {
    if (try Sexp.readFromStringStream(step.heap, stream)) |x| {
        step.give(.val, try step.heap.cons(x, nil));
    } else {
        step.give(.val, nil);
    }
}

pub fn @"ADVANCE-RUN!"(step: *Step, ptr: u32, budget: u32) anyerror!void {
    if (tagOf(budget) != .int or budget >= 1 << 30) return error.InvalidBudget;
    const state = try Step.advance(step.heap, ptr, budget);
    const name: []const u8 = switch (state) {
        .paused => "PAUSED",
        .done => "DONE",
        .failed => "FAILED",
    };
    step.give(.val, try step.heap.intern(name, step.heap.keywordPackage));
}

// Jet indices are stored on tapes. Append new primitives after ADVANCE-RUN!.
pub fn GENSYM(step: *Step) anyerror!void {
    step.give(.val, try step.heap.newSymbol("G", nil));
}

pub fn @"DESCRIBE-VALUE"(step: *Step, x: u32) anyerror!void {
    const bytes = try @import("./sexp-dump.zig").describe(step.tmp, step.heap, x);
    defer step.tmp.free(bytes);
    step.give(.val, try step.heap.newv08(bytes));
}

// Keep offsets compatible with STRING-SLICE and STRING-SEARCH. Byte strings
// can also contain binary data, so validate each scalar before advancing.
pub fn @"UTF8-NEXT"(step: *Step, string: u32, offset: u32) anyerror!void {
    if (tagOf(string) != .v08) return step.failTypeMismatch(string, step.heap.kwd.STRING);
    if (tagOf(offset) != .int) return step.failTypeMismatch(offset, step.heap.kwd.INTEGER);
    const bytes = try step.heap.v08slice(string);
    if (offset > bytes.len) return step.fail(&.{ step.heap.kwd.@"BOUNDS-ERROR", string, offset });
    if (offset == bytes.len) return step.give(.val, nil);
    const width = try std.unicode.utf8ByteSequenceLength(bytes[offset]);
    if (width > bytes.len - offset) return error.InvalidUtf8;
    _ = try std.unicode.utf8Decode(bytes[offset..][0..width]);
    step.give(.val, offset + width);
}
