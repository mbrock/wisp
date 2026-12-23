//! One disposable wasm32 instance per cassette. No host imports. Even the
//! tape reader, printer and suspended Lisp continuation stay inside it.
const std = @import("std");
const Wisp = @import("wisp.zig");
const Sexp = @import("sexp.zig");
const Step = @import("step.zig");
const Tape = @import("tape.zig");
const Key = @import("keys.zig").Key;

pub const wisp_sandbox = true;
pub const panic = std.debug.no_panic;
pub const std_options: std.Options = .{ .logFn = discard };
fn discard(comptime _: std.log.Level, comptime _: @EnumLiteral(), comptime _: []const u8, _: anytype) void {}

const orb = std.heap.wasm_allocator;
var heap: Wisp.Heap = undefined;
var service: Wisp.Heap.Service = .{ .roots = &.{}, .max_bytes = 64 << 20 };
var serial: u48 = 0;
var input: [4096]u8 = undefined;
var output: [8192]u8 = undefined;
var used: usize = 0;
var prefix: usize = 0;
var pending: u32 = Wisp.nil;

pub fn nextKey() Key {
    serial += 1;
    return Key.of(0, serial);
}

export fn allocate(size: usize) ?[*]u8 {
    const bytes = orb.alloc(u8, size) catch return null;
    return bytes.ptr;
}

export fn restore(ptr: [*]u8, size: usize) bool {
    defer orb.free(ptr[0..size]);
    heap = Tape.loadFromMemory(orb, .failing, ptr[0..size]) catch return false;
    heap.service = &service;
    return true;
}

export fn has_entry() bool {
    const sym = heap.intern("CASSETTE-MAIN", heap.pkg) catch return false;
    return (heap.get(.sym, .fun, sym) catch return false) != Wisp.nil;
}

export fn source() [*]u8 {
    return &input;
}

export fn result() [*]const u8 {
    return &output;
}

export fn length() usize {
    return used;
}

// DEFUN and DEFVAR print as part of macro expansion. Implement WRITE
// locally, with the same fixed budget as the result, never a file handle.
pub fn write(step: *Step, strings: []u32) anyerror!void {
    for (strings) |str| {
        const bytes = try heap.v08slice(str);
        if (bytes.len > output.len - prefix) return error.OutputLimit;
        @memcpy(output[prefix..][0..bytes.len], bytes);
        prefix += bytes.len;
    }
    step.give(.val, Wisp.nil);
}

export fn written() usize {
    return prefix;
}

const Status = enum(u32) { value, condition, question, invalid, overflow, failed, picture };

// A picture is an optional first argument to :choose. Rasterize it here:
// no display list, heap pointers or guest-selected sizes cross into the page.
var pixels: [128][160]u32 = undefined;

export fn frame() [*]const u8 {
    return std.mem.asBytes(&pixels).ptr;
}

fn paint(drawing: u32) !void {
    const rects = try heap.v32view(drawing);
    if (rects.len > 2048) return error.BadDrawing;
    for (&pixels) |*row| @memset(row, 0xff000000);
    for (rects) |rect| {
        if (Wisp.tagOf(rect) != .v32) return error.BadDrawing;
        const r = try heap.v32view(rect);
        if (r.len != 5) return error.BadDrawing;
        const x, const y, const w, const h, const rgb = r[0..5].*;
        if (x >= 160 or y >= 128 or w == 0 or h == 0 or
            w > 160 - x or h > 128 - y or rgb > 0xffffff) return error.BadDrawing;
        // Little-endian Wasm memory, read as RGBA bytes by ImageData.
        const rgba = @byteSwap((rgb << 8) | 0xff);
        for (pixels[y..][0..h]) |*row| @memset(row[x..][0..w], rgba);
    }
}

fn display(word: u32, status: Status) Status {
    var writer = std.Io.Writer.fixed(output[prefix..]);
    Sexp.dump(&heap, &writer, word) catch return .overflow;
    used = prefix + writer.end;
    return status;
}

// The handler returns data, never a host callback. Only the play command
// installs it. Console results are always printed, even lookalike vectors.
const play_form =
    \\(call-with-effect-handler :choose
    \\  (fn () (vector (cassette-main)))
    \\  (fn (question resume raise) (vector question resume)))
;

fn playResult(word: u32) !Status {
    const reply = try heap.v32view(word);
    if (reply.len == 1) {
        if (Wisp.tagOf(reply[0]) != .v08) return display(reply[0], .value);
        const text = try heap.v08slice(reply[0]);
        if (text.len > output.len - prefix) return .overflow;
        @memcpy(output[prefix..][0..text.len], text);
        used = prefix + text.len;
        return .value;
    }
    if (reply.len != 2 or Wisp.tagOf(reply[0]) != .v32 or Wisp.tagOf(reply[1]) != .fun) return error.BadReply;
    const request = try heap.v32view(reply[0]);
    const picture = request.len > 0 and Wisp.tagOf(request[0]) == .v32;
    const fields = if (picture) request[1..] else request;
    if (fields.len < 2 or fields.len > 5) return error.BadQuestion;
    if (picture) try paint(request[0]);
    var writer = std.Io.Writer.fixed(output[prefix..]);
    for (fields, 0..) |field, i| {
        if (Wisp.tagOf(field) != .v08) return error.BadQuestion;
        const text = try heap.v08slice(field);
        if (text.len == 0 or text.len > (if (i == 0) @as(usize, 512) else 64) or
            std.mem.indexOfScalar(u8, text, 0) != null) return error.BadQuestion;
        if (i != 0) try writer.writeByte(0);
        try writer.writeAll(text);
    }
    used = prefix + writer.end;
    // No evaluation or collection between this return and answer().
    pending = reply[1];
    return if (picture) .picture else .question;
}

fn evaluate(exp: u32, interactive: bool) Status {
    prefix = 0;
    var run = Step.initRun(exp);
    const value = Step.evaluate(&heap, &run, 0) catch |err| {
        if (err == error.OutOfMemory or err == error.HeapLimit or run.err == Wisp.nil) return .failed;
        return display(run.err, .condition);
    };
    if (interactive) return playResult(value) catch .invalid;
    return display(value, .value);
}

export fn run_form(len: usize) Status {
    var forms = Sexp.readMany(&heap, input[0..len]) catch return .invalid;
    defer forms.deinit(orb);
    if (forms.items.len != 1) return .invalid;
    return evaluate(forms.items[0], false);
}

export fn play() Status {
    return evaluate(Sexp.read(&heap, play_form) catch return .failed, true);
}

export fn answer(index: u32) Status {
    if (pending == Wisp.nil) return .invalid;
    const quoted = Wisp.list(&heap, &[_]u32{ heap.kwd.QUOTE, pending }) catch return .failed;
    pending = Wisp.nil;
    const call = heap.intern("CALL", heap.base) catch return .failed;
    return evaluate(Wisp.list(&heap, &[_]u32{ call, quoted, index }) catch return .failed, true);
}
