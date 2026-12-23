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

pub const Funs = @import("./jets-fun.zig");
pub const Ctls = @import("./jets-ctl.zig");
pub const Webs = @import("./jets-web.zig");

const Wisp = @import("./wisp.zig");
const Step = @import("./step.zig");

// Tapes store jet numbers, including references captured by browser code.
// Keep the original web range reserved even in the native boot generator.
const web_start = 105;
const web_end = web_start + std.meta.declarations(Webs).len;

pub fn isWeb(idx: usize) bool {
    return idx >= web_start and idx < web_end;
}

fn unavailable(_: *Step) anyerror!void {
    return error.AccessDenied;
}

pub const jets = blk: {
    const core = makeOpArray(Ctls, .ctl) ++ makeOpArray(Funs, .fun);
    const web: [web_end - web_start]Op = if (Wisp.browser) makeOpArray(Webs, .fun) else @splat(.{ .txt = "", .ilk = .fun, .tag = .f0, .fun = unavailable, .ambient = true });
    break :blk core[0..web_start].* ++ web ++ core[web_start..].*;
};

const std = @import("std");
const assert = std.debug.assert;
const expectEqual = std.testing.expectEqual;
const expectEqualStrings = std.testing.expectEqualStrings;

const EnumArray = std.enums.EnumArray;

const Ptr = Wisp.Ptr;

pub const Rest = struct { arg: u32 };

pub const FnTag = enum {
    f0x,
    f0r,
    f0,
    f1,
    f1x,
    f2x,
    f1r,
    f2,
    f3,
    f4,
    f5,

    pub fn from(comptime T: type) FnTag {
        return switch (T) {
            fn (*Step) anyerror!void => .f0,
            fn (*Step, u32) anyerror!void => .f1,
            fn (*Step, u32, u32) anyerror!void => .f2,
            fn (*Step, u32, u32, u32) anyerror!void => .f3,
            fn (*Step, u32, u32, u32, u32) anyerror!void => .f4,
            fn (*Step, u32, u32, u32, u32, u32) anyerror!void => .f5,

            fn (*Step, Rest) anyerror!void => .f0r,
            fn (*Step, u32, Rest) anyerror!void => .f1r,
            fn (*Step, []u32) anyerror!void => .f0x,
            fn (*Step, u32, []u32) anyerror!void => .f1x,
            fn (*Step, u32, u32, []u32) anyerror!void => .f2x,

            else => @compileLog("unhandled op type", T),
        };
    }

    pub fn functionType(comptime self: FnTag) type {
        return switch (self) {
            .f0 => *const fn (*Step) anyerror!void,
            .f1 => *const fn (*Step, u32) anyerror!void,
            .f2 => *const fn (*Step, u32, u32) anyerror!void,
            .f3 => *const fn (*Step, u32, u32, u32) anyerror!void,
            .f4 => *const fn (*Step, u32, u32, u32, u32) anyerror!void,
            .f5 => *const fn (*Step, u32, u32, u32, u32, u32) anyerror!void,

            .f0r => *const fn (*Step, Rest) anyerror!void,
            .f0x => *const fn (*Step, []u32) anyerror!void,
            .f1r => *const fn (*Step, u32, Rest) anyerror!void,
            .f1x => *const fn (*Step, u32, []u32) anyerror!void,
            .f2x => *const fn (*Step, u32, u32, []u32) anyerror!void,
        };
    }

    pub fn cast(comptime this: FnTag, x: anytype) this.functionType() {
        return @as(this.functionType(), @ptrCast(@alignCast(x)));
    }
};

pub const Ilk = enum { fun, ctl };

pub const Op = struct {
    txt: []const u8,
    ilk: Ilk,
    tag: FnTag,
    fun: *const anyopaque,
    ambient: bool,
};

fn ambient(name: []const u8) bool {
    for ([_][]const u8{ "LOAD", "SAVE", "READ-LINE", "READ-FROM-STDIN", "READ-BYTES", "PRINT", "WRITE", "WTF", "DEBUGGER" }) |op| {
        if (std.mem.eql(u8, name, op)) return true;
    }
    return false;
}

fn makeOpArray(
    comptime S: type,
    comptime ilk: Ilk,
) [std.meta.declarations(S).len]Op {
    @setEvalBranchQuota(20000);
    const decls = std.meta.declarations(S);
    var ops: [decls.len]Op = undefined;

    inline for (decls, 0..) |name, i| {
        const f = @field(S, name);
        if (@hasDecl(@import("root"), "wisp_sandbox")) {
            if (std.mem.eql(u8, name, "WRITE")) {
                ops[i] = .{ .txt = name, .ilk = ilk, .tag = .f0x, .fun = @import("root").write, .ambient = false };
                continue;
            }
            if (ambient(name) or std.mem.eql(u8, name, "WRITE-ERROR")) {
                ops[i] = .{ .txt = name, .ilk = ilk, .tag = .f0, .fun = unavailable, .ambient = true };
                continue;
            }
        }
        ops[i] = .{
            .txt = name,
            .ilk = ilk,
            .tag = FnTag.from(@TypeOf(f)),
            .fun = f,
            .ambient = S == Webs or ambient(name),
        };
    }

    return ops;
}

test "ops" {
    try expectEqual(jets[0].txt, "QUOTE");
    try expectEqualStrings("READ-FROM-STRING-STREAM!", jets[104].txt);
    try expectEqualStrings("ADVANCE-RUN!", jets[122].txt);
}

pub fn load(heap: *Wisp.Heap) !void {
    inline for (jets, 0..) |jet, i| {
        if (comptime !Wisp.browser and isWeb(i)) continue;
        const sym = try heap.intern(jet.txt, heap.base);
        try heap.set(.sym, .fun, sym, Wisp.Imm.make(.jet, i).word());
    }
}

pub fn loadWeb(heap: *Wisp.Heap) !void {
    if (!Wisp.browser) return;

    inline for (jets[web_start..web_end], web_start..) |jet, i| {
        const sym = try heap.intern(jet.txt, heap.base);
        try heap.set(.sym, .fun, sym, Wisp.Imm.make(.jet, i).word());
    }
}
