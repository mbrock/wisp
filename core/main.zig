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

const Arrow = @import("./arrow.zig");
const File = @import("./file.zig");
const Jets = @import("./jets.zig");
const Sexp = @import("./sexp.zig");
const Wisp = @import("./wisp.zig");
const Tape = @import("./tape.zig");

const maxCodeSize = megabytes(1);

fn megabytes(bytes: usize) usize {
    return bytes * 1024 * 1024;
}

pub fn makeHeap(orb: Wisp.Orb, cap: std.Io) !Wisp.Heap {
    var heap = try Wisp.Heap.init(orb, cap, .e0);

    try Jets.load(&heap);
    try heap.cookBase();
    try heap.cookRepl();

    return heap;
}

pub fn main(init: std.process.Init) anyerror!void {
    const orb = init.gpa;
    const cap = init.io;

    var arena = std.heap.ArenaAllocator.init(orb);
    defer arena.deinit();

    const tmp = arena.allocator();

    var args = try init.minimal.args.iterateAllocator(tmp);

    var stdout_buf: [4096]u8 = undefined;
    var stdout_writer = std.Io.File.stdout().writer(cap, &stdout_buf);
    const stdout = &stdout_writer.interface;
    defer stdout.flush() catch {};

    var stderr_buf: [4096]u8 = undefined;
    var stderr_writer = std.Io.File.stderr().writer(cap, &stderr_buf);
    const stderr = &stderr_writer.interface;
    defer stderr.flush() catch {};

    _ = args.skip(); // skip the program name

    const cmd = args.next() orelse return help(stderr);

    if (std.mem.eql(u8, cmd, "run")) {
        const path = args.next() orelse return help(stderr);
        const root = try File.cwd(tmp);
        const code = try root.readFileAlloc(cap, path, tmp, .limited(maxCodeSize));

        var heap = try Wisp.Heap.fromEmbeddedCore(orb, cap);
        defer heap.deinit();

        const result = try heap.load(code);
        const pretty = try Sexp.prettyPrint(&heap, result, 62);
        defer orb.free(pretty);
        try stdout.print("{s}\n", .{pretty});
        try stdout.flush();
    } else if (std.mem.eql(u8, cmd, "drive")) {
        const input = args.next() orelse return help(stderr);
        const output = args.next() orelse return help(stderr);
        var heap = if (std.mem.eql(u8, input, "-"))
            try Wisp.Heap.fromEmbeddedCore(orb, cap)
        else
            try Tape.load(orb, cap, input);
        defer heap.deinit();

        var buffer: [4096]u8 = undefined;
        var reader = std.Io.File.stdin().readerStreaming(cap, &buffer);
        const Step = @import("./step.zig");
        while (try Sexp.readValueFromStream(&heap, &reader.interface)) |form| {
            var run = Step.initRun(form);
            const result = try Step.evaluate(&heap, &run, 0);
            // Return the reply only once the staging file is complete. Only
            // heap roots, not the temporary reply, belong in the next image.
            const reply = try Sexp.printAlloc(orb, &heap, result);
            defer orb.free(reply);
            try @import("./tidy.zig").gc(&heap, &.{});
            try Tape.save(&heap, output);
            try stdout.print("{s}\n", .{reply});
            try stdout.flush();
        }
    } else if (std.mem.eql(u8, cmd, "serve")) {
        switch (@import("builtin").os.tag) {
            .linux, .macos => {
                const port = try std.fmt.parseInt(u16, args.next() orelse return help(stderr), 10);
                const path = args.next() orelse return help(stderr);
                const code = try std.Io.Dir.cwd().readFileAlloc(cap, path, tmp, .limited(maxCodeSize));
                var assets: std.ArrayList([]const u8) = .empty;
                while (args.next()) |asset| try assets.append(tmp, asset);
                try @import("http.zig").serve(orb, cap, port, code, assets.items);
            },
            else => return error.UnsupportedPlatform,
        }
    } else if (std.mem.eql(u8, cmd, "keygen")) {
        const key = @import("./keys.zig").generate(cap);
        try stdout.print("{s}\n", .{key.toZB32()});
        try stdout.flush();
    } else if (std.mem.eql(u8, cmd, "repl-zig")) {
        try @import("./repl.zig").repl(cap);
    } else if (std.mem.eql(u8, cmd, "repl")) {
        var heap = try Wisp.Heap.fromEmbeddedCore(orb, cap);
        _ = try heap.load("(repl)");
        try stderr.print(";; repl finished\n", .{});
        try stderr.flush();
        @breakpoint();
    } else if (std.mem.eql(u8, cmd, "eval")) {
        const code = args.next() orelse return help(stderr);

        var heap = try Wisp.Heap.fromEmbeddedCore(orb, cap);
        const result = try heap.load(code);
        const pretty = try Sexp.prettyPrint(&heap, result, 62);
        try stdout.print("{s}\n", .{pretty});
        try stdout.flush();
    } else if (std.mem.eql(u8, cmd, "core")) {
        const name = args.next() orelse return help(stderr);

        var heap = try makeHeap(orb, cap);
        try @import("./tidy.zig").gc(&heap, &.{});
        try @import("./tape.zig").save(&heap, name);
    } else if (std.mem.eql(u8, cmd, "arrow")) {
        const name = args.next() orelse return help(stderr);

        var heap = try makeHeap(orb, cap);
        defer heap.deinit();
        try @import("./tidy.zig").gc(&heap, &.{});
        try Arrow.save(&heap, name);
    } else if (std.mem.eql(u8, cmd, "load")) {
        const name = args.next() orelse return help(stderr);

        var heap = try @import("./tape.zig").load(orb, cap, name);
        _ = try heap.load("(repl)");
    } else {
        try help(stderr);
    }
}

fn help(stderr: anytype) !void {
    try stderr.writeAll(
        \\usage: wisp <command>
        \\
        \\Commands:
        \\
        \\  wisp run        run a program
        \\  wisp drive INPUT|- OUTPUT   stage a tape after each form on stdin
        \\  wisp serve PORT APP.wisp [[NAME=]FILE ...]   serve routes on loopback
        \\  wisp repl       start a REPL
        \\  wisp core       save a boot core
        \\  wisp arrow      export a heap as one Arrow IPC file
        \\  wisp load       load a boot core
        \\  wisp keygen     print a unique key
        \\  wisp version    print the Wisp version
        \\
    );
}
