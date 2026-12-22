// Build alongside the core sources. Match wisp_eval's unbounded evaluation.
const std = @import("std");
const Wisp = @import("wisp.zig");
const Step = @import("step.zig");
const Sexp = @import("sexp.zig");

pub fn main(init: std.process.Init) !void {
    if (@import("builtin").zig_backend != .stage2_llvm) @compileError("use LLVM for this comparison");
    const allocator = init.arena.allocator();
    var args = try init.minimal.args.iterateAllocator(allocator);
    _ = args.skip();
    var heap = try Wisp.Heap.fromEmbeddedCore(init.gpa, init.io);
    defer heap.deinit();
    if (try heap.load(args.next().?) != 1) return error.BadSetup;
    var warm = Step.initRun(try Sexp.read(&heap, args.next().?));
    if (try Step.evaluate(&heap, &warm, 0) != 1) return error.BadWarmup;
    var run = Step.initRun(try Sexp.read(&heap, args.next().?));
    const clock = std.Io.Clock.awake;
    const start = clock.now(init.io).nanoseconds;
    const value = try Step.evaluate(&heap, &run, 0);
    const elapsed = clock.now(init.io).nanoseconds - start;
    if (value != 1) return error.BadResult;
    var buf: [64]u8 = undefined;
    var out = std.Io.File.stdout().writerStreaming(init.io, &buf);
    try out.interface.print("{d}\n", .{elapsed});
    try out.interface.flush();
}
