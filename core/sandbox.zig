//! One disposable wasm32 instance per cassette or program. No host imports. Even the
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
var scope: u32 = Wisp.nil;
var image: [2 << 20]u8 = undefined;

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

const Status = enum(u32) { value, condition, question, invalid, overflow, failed, picture, tool };
const Mode = enum { console, play, code };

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

// The handler returns data, never a host callback. Console results are
// always printed, even lookalike vectors. The host chooses the protocol.
const play_form =
    \\(call-with-effect-handler :choose
    \\  (fn () (vector (cassette-main)))
    \\  (fn (question resume raise) (vector question resume)))
;

fn effectResult(word: u32, mode: Mode) !Status {
    const reply = try heap.v32view(word);
    if (reply.len == 1) {
        if (mode == .code or Wisp.tagOf(reply[0]) != .v08) return display(reply[0], .value);
        const text = try heap.v08slice(reply[0]);
        if (text.len > output.len - prefix) return .overflow;
        @memcpy(output[prefix..][0..text.len], text);
        used = prefix + text.len;
        return .value;
    }
    if (reply.len != 2 or Wisp.tagOf(reply[0]) != .v32 or Wisp.tagOf(reply[1]) != .fun) return error.BadReply;
    const request = try heap.v32view(reply[0]);
    const picture = mode == .play and request.len > 0 and Wisp.tagOf(request[0]) == .v32;
    // CHOOSE includes the lexical environment at the call site. Like the
    // picture above, this is data for display, never authority for the host.
    const scoped = mode == .code and request.len > 0 and (request[0] == Wisp.nil or Wisp.tagOf(request[0]) == .duo);
    scope = if (scoped) request[0] else Wisp.nil;
    const fields = if (picture or scoped) request[1..] else request;
    if (fields.len < 2 or fields.len > 5) return error.BadQuestion;
    if (picture) try paint(request[0]);
    var writer = std.Io.Writer.fixed(output[prefix..]);
    for (fields, 0..) |field, i| {
        if (Wisp.tagOf(field) != .v08) return error.BadQuestion;
        const text = try heap.v08slice(field);
        if (text.len == 0 or text.len > (if (i == 0 or mode == .code) @as(usize, 512) else 64) or
            std.mem.indexOfScalar(u8, text, 0) != null) return error.BadQuestion;
        if (i != 0) try writer.writeByte(0);
        try writer.writeAll(text);
    }
    used = prefix + writer.end;
    pending = reply[1];
    if (mode == .code) return .tool;
    return if (picture) .picture else .question;
}

fn evaluate(exp: u32, mode: Mode) Status {
    prefix = 0;
    var run = Step.initRun(exp);
    const value = Step.evaluate(&heap, &run, 0) catch |err| {
        if (err == error.OutOfMemory or err == error.HeapLimit or run.err == Wisp.nil) return .failed;
        return display(run.err, .condition);
    };
    if (mode != .console) return effectResult(value, mode) catch .invalid;
    return display(value, .value);
}

export fn run_form(len: usize) Status {
    return runForm(len, .console);
}

export fn run_code(len: usize) Status {
    return runForm(len, .code);
}

fn runForm(len: usize, mode: Mode) Status {
    var forms = Sexp.readMany(&heap, input[0..len]) catch return .invalid;
    defer forms.deinit(orb);
    if (forms.items.len != 1) return .invalid;
    return evaluate(forms.items[0], mode);
}

export fn play() Status {
    return evaluate(Sexp.read(&heap, play_form) catch return .failed, .play);
}

export fn answer(index: u32) Status {
    return deliver(index, .play);
}

// Render a bounded preview here, before compaction. No guest pointers or
// executable guest image are passed to the browser's trusted inspector.
export fn locals() usize {
    var writer = std.Io.Writer.fixed(&output);
    var env = scope;
    for (0..16) |_| {
        if (env == Wisp.nil) break;
        const pair = heap.row(.duo, env) catch break;
        const bindings = heap.v32view(pair.car) catch break;
        var i: usize = 0;
        while (i + 1 < bindings.len) : (i += 2) {
            const name = heap.symstrslice(bindings[i]) catch continue;
            writer.print("{s} = ", .{name}) catch return writer.end;
            var preview = std.Io.Writer.fixed(writer.buffer[writer.end..][0..@min(240, writer.buffer.len - writer.end)]);
            Sexp.dump(&heap, &preview, bindings[i + 1]) catch {
                writer.writeAll("<large value>\n") catch return writer.end;
                continue;
            };
            writer.end += preview.end;
            writer.writeByte('\n') catch return writer.end;
        }
        env = pair.cdr;
    }
    return writer.end;
}

// Pin zero is reserved for the sandbox between effects. Normal pins start
// at one. Both live delivery and restoration consume the same saved state.
export fn checkpoint() ?[*]const u8 {
    if (pending == Wisp.nil) return null;
    const state = heap.newv32(&.{ pending, @intCast(serial >> 24), @intCast(serial & 0xffffff) }) catch return null;
    heap.pins.put(orb, 0, state) catch return null;
    pending = Wisp.nil;
    scope = Wisp.nil;
    @import("tidy.zig").gc(&heap, &.{}) catch return null;
    used = Tape.writeToMemory(&heap, &image) catch return null;
    return &image;
}

// Read-only tools return triples in reverse row order. A field is a
// nonnegative fixnum or a high-bit length followed by literal UTF-8.
// File contents never pass through the reader or become expressions.
export fn supply(ptr: [*]u8, len: usize) Status {
    defer orb.free(ptr[0..len]);
    const state = heap.pins.get(0) orelse return .invalid;
    const words = heap.v32view(state) catch return .invalid;
    if (words.len != 3 or Wisp.tagOf(words[0]) != .fun or words[1] >= 1 << 24 or words[2] >= 1 << 24) return .invalid;
    pending = words[0];
    serial = (@as(u48, words[1]) << 24) | words[2];
    _ = heap.pins.swapRemove(0);
    var reader = std.Io.Reader.fixed(ptr[0..len]);
    var rows = Wisp.nil;
    while (reader.seek < len) {
        var fields: [3]u32 = undefined;
        for (&fields) |*field| {
            const n = reader.takeInt(u32, .little) catch return .invalid;
            if (n >= 0x40000000 and n < 0x80000000) return .invalid;
            field.* = if (n < 0x80000000) n else heap.newv08(reader.take(n & 0x7fffffff) catch return .invalid) catch return .failed;
        }
        rows = heap.cons(Wisp.list(&heap, &fields) catch return .failed, rows) catch return .failed;
    }
    return deliver(Wisp.list(&heap, &[_]u32{ heap.kwd.QUOTE, rows }) catch return .failed, .code);
}

fn deliver(value: u32, mode: Mode) Status {
    if (pending == Wisp.nil) return .invalid;
    const quoted = Wisp.list(&heap, &[_]u32{ heap.kwd.QUOTE, pending }) catch return .failed;
    pending = Wisp.nil;
    const call = heap.intern("CALL", heap.base) catch return .failed;
    return evaluate(Wisp.list(&heap, &[_]u32{ call, quoted, value }) catch return .failed, mode);
}
