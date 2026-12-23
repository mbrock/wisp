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
const Jets = @import("./jets.zig");
const Prty = @import("./sexp-prty.zig");

const Heap = Wisp.Heap;

test "print one" {
    var allocating = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer allocating.deinit();
    try allocating.writer.print("{}", .{1});
    try std.testing.expectEqualStrings("1", allocating.writer.buffered());
}

pub fn expectDump(
    expected: []const u8,
    heap: *Heap,
    x: u32,
) !void {
    const actual = try printAlloc(std.testing.allocator, heap, x);
    defer std.testing.allocator.free(actual);
    try std.testing.expectEqualStrings(expected, actual);
}

pub fn printAlloc(
    allocator: std.mem.Allocator,
    heap: *Heap,
    word: u32,
) ![]const u8 {
    var allocating = std.Io.Writer.Allocating.init(allocator);
    errdefer allocating.deinit();
    try dump(heap, &allocating.writer, word);
    return try allocating.toOwnedSlice();
}

pub fn warn(prefix: []const u8, heap: *Heap, word: u32) !void {
    if (comptime @import("builtin").os.tag == .freestanding) return error.AccessDenied;
    const s = try Prty.prettyPrint(heap, word, 72);
    defer heap.orb.free(s);
    var stderr_buf: [4096]u8 = undefined;
    var stderr_writer = std.Io.File.stderr().writer(heap.cap, &stderr_buf);
    const stderr = &stderr_writer.interface;
    try stderr.print("; {s}\n{s}\n", .{ prefix, s });
    try stderr.flush();
}

pub fn dump(heap: *Heap, out: anytype, x: u32) anyerror!void {
    return dumpValue(heap, out, x, null);
}

// A presentation, not a serializer. Bound even atom output (e.g. a symbol
// name) without allocating a temporary copy of the full text.
pub fn describe(allocator: std.mem.Allocator, heap: *Heap, word: u32) ![]const u8 {
    var buf: [Preview.max_bytes]u8 = undefined;
    var preview = Preview{ .heap = heap, .out = .fixed(&buf) };
    preview.value(word, 0) catch |err| switch (err) {
        error.WriteFailed => {
            preview.out.end = utf8Prefix(preview.out.buffered(), buf.len - 3).len;
            try preview.out.writeAll("...");
        },
        else => return err,
    };
    return allocator.dupe(u8, preview.out.buffered());
}

fn utf8Prefix(bytes: []const u8, limit: usize) []const u8 {
    if (bytes.len <= limit) return bytes;
    var end = limit;
    while (end > 0 and bytes[end] & 0xc0 == 0x80) end -= 1;
    return bytes[0..end];
}

const Preview = struct {
    const max_bytes = 1024;
    const max_values = 128;
    const max_depth = 16;

    heap: *Heap,
    out: std.Io.Writer,
    remaining: usize = max_values,
    seen: [max_values]u32 = undefined,
    active: [max_values]bool = undefined,
    count: usize = 0,

    // A repeated ancestor closes a cycle; a completed subtree is shared.
    // Charge the same budget for a list's spine as for vector elements.
    fn visit(self: *Preview, x: u32) ?[]const u8 {
        if (self.remaining == 0) return "...";
        self.remaining -= 1;
        switch (Wisp.tagOf(x)) {
            .duo, .v32 => {
                if (std.mem.findScalar(u32, self.seen[0..self.count], x)) |i|
                    return if (self.active[i]) "#<cycle>" else "#<shared>";
                self.seen[self.count] = x;
                self.active[self.count] = true;
                self.count += 1;
            },
            else => {},
        }
        return null;
    }

    fn value(self: *Preview, x: u32, depth: usize) anyerror!void {
        const out = &self.out;
        const start = self.count;
        // All conses on this spine stay active while printing their tails.
        defer @memset(self.active[start..self.count], false);
        if (self.visit(x)) |marker| return out.writeAll(marker);
        switch (Wisp.tagOf(x)) {
            .duo => {
                if (depth >= max_depth) return out.writeAll("...");
                try out.writeByte('(');
                var cur = x;
                while (true) {
                    const pair = try self.heap.row(.duo, cur);
                    try self.value(pair.car, depth + 1);
                    cur = pair.cdr;
                    if (cur == Wisp.nil) break;
                    if (Wisp.tagOf(cur) != .duo) {
                        try out.writeAll(" . ");
                        try self.value(cur, depth + 1);
                        break;
                    }
                    if (self.visit(cur)) |marker| {
                        try out.print(" . {s}", .{marker});
                        break;
                    }
                    try out.writeByte(' ');
                }
                try out.writeByte(')');
            },
            .v32 => {
                if (depth >= max_depth) return out.writeAll("...");
                try out.writeByte('[');
                for (try self.heap.v32view(x), 0..) |item, i| {
                    if (i != 0) try out.writeByte(' ');
                    if (self.remaining == 0) {
                        try out.writeAll("...");
                        break;
                    }
                    try self.value(item, depth + 1);
                }
                try out.writeByte(']');
            },
            .v08 => {
                const bytes = try self.heap.v08slice(x);
                const text = utf8Prefix(bytes, 256);
                try out.writeByte('"');
                for (text) |c| switch (c) {
                    '\n' => try out.writeAll("\\n"),
                    '"' => try out.writeAll("\\\""),
                    '\\' => try out.writeAll("\\\\"),
                    else => try out.writeByte(c),
                };
                if (text.len < bytes.len) try out.writeAll("...");
                try out.writeByte('"');
            },
            .run => try out.writeAll("#<run>"),
            .ktx => try out.writeAll("#<continuation>"),
            .sys => if (x == Wisp.zap) try out.writeAll("#<ZAP>") else try dump(self.heap, out, x),
            else => try dump(self.heap, out, x),
        }
    }
};

// A run can close over a binding that points back to the run itself.
// Track only the active path, so shared siblings still print normally.
const RunPath = struct { ptr: u32, parent: ?*const RunPath };

fn dumpValue(heap: *Heap, out: anytype, x: u32, runs: ?*const RunPath) anyerror!void {
    switch (Wisp.tagOf(x)) {
        .int => try out.print("{d}", .{@as(i31, @bitCast(@as(u31, @intCast(x))))}),

        .sys => {
            switch (x) {
                Wisp.nil => try out.print("NIL", .{}),
                Wisp.t => try out.print("T", .{}),
                Wisp.top => try out.print("#<TOP>", .{}),
                Wisp.nah => try out.print("#<NAH>", .{}),
                else => unreachable,
            }
        },

        .sym => {
            const sym = try heap.row(.sym, x);
            const pkg = sym.pkg;
            const name = try heap.v08slice(sym.str);
            if (pkg == Wisp.nil) {
                try out.print("#:{s}", .{name});
            } else if (pkg == heap.keywordPackage) {
                try out.print(":{s}", .{name});
            } else if (pkg == heap.keyPackage) {
                try out.print("{s}", .{name});
            } else if (pkg == heap.pkg) {
                try out.print("{s}", .{name});
            } else {
                const pkgname = try heap.get(.pkg, .nam, pkg);
                const pkgstr = try heap.v08slice(pkgname);
                try out.print("{s}:{s}", .{ pkgstr, name });
            }
        },

        .v08 => {
            const s = heap.v08slice(x) catch "<bad string>";
            try out.print("\"{s}\"", .{s});
        },

        .v32 => {
            try out.print("#<", .{});
            const xs = try heap.v32slice(x);
            for (xs, 0..) |y, i| {
                if (i > 0) try out.print(" ", .{});
                try dumpValue(heap, out, y, runs);
            }
            try out.print(">", .{});
        },

        .duo => {
            try out.print("(", .{});
            var cur = x;

            loop: while (cur != Wisp.nil) {
                const cons = try heap.row(.duo, cur);
                try dumpValue(heap, out, cons.car, runs);
                switch (Wisp.tagOf(cons.cdr)) {
                    .duo => {
                        try out.print(" ", .{});
                        cur = cons.cdr;
                    },
                    else => {
                        if (cons.cdr != Wisp.nil) {
                            try out.print(" . ", .{});
                            try dumpValue(heap, out, cons.cdr, runs);
                        }
                        break :loop;
                    },
                }
            }

            try out.print(")", .{});
        },

        .pkg => {
            try out.print("<package>", .{});
        },

        .ktx => {
            const ktx = try heap.row(.ktx, x);
            try out.print("<%ktx", .{});
            inline for (comptime std.meta.fieldNames(@TypeOf(ktx))) |name| {
                try out.print(" {s}=", .{name});
                try dumpValue(heap, out, @field(ktx, name), runs);
            }
            try out.print(">", .{});
        },

        .fun => {
            const sym = try heap.get(.fun, .sym, x);
            if (sym == Wisp.nil)
                try out.print("#<ANONYMOUS-FUNCTION>", .{})
            else
                try out.print("#'{s}", .{try heap.symstrslice(sym)});
        },

        .mac => {
            const sym = try heap.get(.mac, .sym, x);
            if (sym == Wisp.nil)
                try out.print("#<ANONYMOUS-MACRO>", .{})
            else
                try out.print("#'{s}", .{try heap.symstrslice(sym)});
        },

        .jet => {
            const jet = Jets.jets[Wisp.Imm.from(x).idx];
            try out.print("{s}", .{jet.txt});
        },

        .run => {
            var cursor = runs;
            while (cursor) |entry| : (cursor = entry.parent) {
                if (entry.ptr == x) return out.print("#<recursive run>", .{});
            }
            const path = RunPath{ .ptr = x, .parent = runs };
            const run = try heap.row(.run, x);
            try out.print("<run", .{});
            inline for (comptime std.meta.fieldNames(@TypeOf(run))) |name| {
                try out.print(" {s}=", .{name});
                try dumpValue(heap, out, @field(run, name), &path);
            }
            try out.print(">", .{});
        },

        .ext => {
            const ext = try heap.row(.ext, x);
            try out.print("#<ext {d}>", .{ext.idx});
        },

        else => |t| try out.print("<{any}>", .{t}),
    }
}

fn expectPrintResult(heap: *Heap, expected: []const u8, x: u32) !void {
    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();

    try dump(heap, &out.writer, x);
    try std.testing.expectEqualStrings(expected, out.written());
}

test "print fixnum" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(&heap, "1", 1);
    try expectPrintResult(&heap, "1073741823", 0x3fffffff);
    try expectPrintResult(&heap, "-1073741824", 0x40000000);
    try expectPrintResult(&heap, "-1", 0x7fffffff);
}

fn expectDescription(heap: *Heap, expected: []const u8, x: u32) !void {
    const actual = try describe(std.testing.allocator, heap, x);
    defer std.testing.allocator.free(actual);
    try std.testing.expectEqualStrings(expected, actual);
}

test "describe small values and opaque execution state" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    const pair = try heap.cons(0x7fffffff, 2);
    const text = try heap.newv08("λ\n\"\\");
    try expectDescription(&heap, "[(NIL T) (-1 . 2) \"λ\\n\\\"\\\\\"]", try heap.newv32(&.{
        try Wisp.list(&heap, [_]u32{ Wisp.nil, Wisp.t }), pair, text,
    }));

    const run = try heap.new(.run, @import("step.zig").initRun(pair));
    const fun = try heap.new(.fun, .{ .sym = Wisp.nil, .exp = pair, .env = run, .par = Wisp.nil, .cnt = 0 });
    try heap.set(.duo, .cdr, pair, pair);
    try expectDescription(&heap, "[#<run> #<ANONYMOUS-FUNCTION>]", try heap.newv32(&.{ run, fun }));
}

test "describe cycles and sharing across list spines and vectors" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    const tail = try heap.cons(2, Wisp.nil);
    const list = try heap.cons(1, tail);
    const vec = try heap.newv32(&.{ list, tail });
    try expectDescription(&heap, "[[(1 2) #<shared>] #<shared>]", try heap.newv32(&.{ vec, vec }));
    try expectDescription(&heap, "((2) . #<shared>)", try heap.cons(tail, tail));
    try heap.set(.duo, .cdr, tail, list);
    try expectDescription(&heap, "(1 2 . #<cycle>)", list);
    try heap.set(.duo, .car, list, vec);
    (try heap.v32slice(vec))[1] = vec;
    try expectDescription(&heap, "[(#<cycle> 2 . #<cycle>) #<cycle>]", vec);
}

test "describe bounds nesting, traversal and UTF-8 output" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    var deep: u32 = 0;
    for (0..1000) |_| deep = try heap.cons(deep, Wisp.nil);
    const open: [Preview.max_depth]u8 = @splat('(');
    const close: [Preview.max_depth]u8 = @splat(')');
    try expectDescription(&heap, open ++ "..." ++ close, deep);
    const items: [1000]u32 = @splat(0);
    const wide = try describe(std.testing.allocator, &heap, try heap.newv32(&items));
    defer std.testing.allocator.free(wide);
    try std.testing.expectEqual(Preview.max_values - 1, std.mem.count(u8, wide, "0"));
    try std.testing.expect(std.mem.endsWith(u8, wide, "...]"));

    const head: [255]u8 = @splat('a');
    const rest: [2048]u8 = @splat('b');
    try expectDescription(&heap, "\"" ++ head ++ "...\"", try heap.newv08(head ++ "λ" ++ rest));
    const name: [Preview.max_bytes - 6]u8 = @splat('a');
    const symbol = try heap.newSymbol(name ++ "λ" ++ rest, Wisp.nil);
    const bytes = try describe(std.testing.allocator, &heap, symbol);
    defer std.testing.allocator.free(bytes);
    try std.testing.expect(bytes.len <= Preview.max_bytes);
    try std.testing.expect(std.unicode.utf8ValidateSlice(bytes));
    try std.testing.expect(std.mem.endsWith(u8, bytes, "..."));
}

test "print constants" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(&heap, "NIL", Wisp.nil);
    try expectPrintResult(&heap, "T", Wisp.t);
}

test "print lists" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(
        &heap,
        "(1 2 3)",
        try Wisp.list(&heap, [_]u32{ 1, 2, 3 }),
    );

    try expectPrintResult(&heap, "(1 . 2)", try heap.cons(1, 2));
}

test "print symbols" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(
        &heap,
        "FOO",
        try heap.intern("FOO", heap.base),
    );
}

test "print uninterned symbols" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(
        &heap,
        "#:FOO",
        try heap.newSymbol("FOO", Wisp.nil),
    );
}

test "print keys" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try expectPrintResult(
        &heap,
        "~20220314.8NJAFJ7WJF",
        try heap.newSymbol("~20220314.8NJAFJ7WJF", heap.keyPackage),
    );
}

// test "print structs" {
//     var heap = try Heap.init(std.testing.allocator);
//     defer heap.deinit();

//     try expectPrintResult(
//         &heap,
//         "«instance PACKAGE \"WISP\"»",
//         0,
//     );
// }

test "print strings" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e1);
    defer heap.deinit();

    try expectPrintResult(
        &heap,
        "\"hello\"",
        try heap.newv08("hello"),
    );
}
