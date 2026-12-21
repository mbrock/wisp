//! Emit deterministic, populated snapshots in the current working directory.
const std = @import("std");
const W = @import("wisp.zig");
const Tape = @import("tape.zig");
const Arrow = @import("arrow.zig");
const Step = @import("step.zig");
const Tidy = @import("tidy.zig");

pub fn main(init: std.process.Init) !void {
    var h = try W.Heap.fromEmbeddedCore(init.gpa, init.io);
    defer h.deinit();
    _ = try h.load("(set-symbol-function! 'print (fn (x &optional stream) x))");
    _ = try h.load(@embedFile("lisp/repo-benchmarks.wisp"));
    // Keep the temporary objects so we can inspect a populated frame table.
    if (try Step.evalString(&h, "(%benchmark-stdlib 12)") != 66) return error.WrongResult;
    try Arrow.save(&h, "pipeline.arrow");
    try Tape.save(&h, "pipeline.tape");
    // Controlled single-field edit, then restore before collecting.
    const frames = h.tab(.ktx);
    var i: usize = 0;
    while (i < frames.list.len) : (i += 32) frames.cell(.acc, i).* ^= 2;
    try Tape.save(&h, "edited.tape");
    i = 0;
    while (i < frames.list.len) : (i += 32) frames.cell(.acc, i).* ^= 2;
    try Tidy.gc(&h, &.{});
    try Tape.save(&h, "live.tape");
    try Tidy.gc(&h, &.{});
    try Tape.save(&h, "recopied.tape");
}
