const std = @import("std");
const word = @import("word.zig");

const Layout = enum { soa, aos, frames, flat };

// Only pointer tags have tables. Keep the build flags in sync with the heap.
const Table = blk: {
    var names: [word.pointerTags.len][:0]const u8 = undefined;
    var values: [word.pointerTags.len]u5 = undefined;
    for (word.pointerTags, 0..) |tag, i| {
        names[i] = @tagName(tag);
        values[i] = @backingInt(@as(word.Tag, tag));
    }
    break :blk @Enum(u5, .exhaustive, &names, &values);
};

fn heapOptions(b: *std.Build, layout: Layout, rows: []const Table) *std.Build.Step.Options {
    var mask: u32 = switch (layout) {
        .soa, .flat => 0,
        .frames => 1 << @backingInt(Table.ktx),
        .aos => std.math.maxInt(u32),
    };
    for (rows) |table| mask |= @as(u32, 1) << @backingInt(table);
    const options = b.addOptions();
    options.addOption(u32, "row_mask", mask);
    options.addOption(bool, "direct_columns", layout == .flat);
    return options;
}

fn addNanoarrow(
    b: *std.Build,
    name: []const u8,
    target: std.Build.ResolvedTarget,
    optimize: std.builtin.OptimizeMode,
    c_flags: []const []const u8,
) *std.Build.Step.Compile {
    const module = b.createModule(.{
        .target = target,
        .optimize = optimize,
        .link_libc = true,
    });
    module.addIncludePath(
        b.path("vendor/nanoarrow/include"),
    );
    module.addCSourceFiles(.{
        .root = b.path("vendor/nanoarrow"),
        .files = &.{
            "src/nanoarrow.c",
            "src/nanoarrow_ipc.c",
            "src/flatcc.c",
        },
        .flags = c_flags,
    });
    return b.addLibrary(.{
        .name = name,
        .root_module = module,
    });
}

pub fn build(b: *std.Build) void {
    const optimize = b.standardOptimizeOption(.{});
    const standardTarget = b.standardTargetOptions(.{});
    const layout = b.option(Layout, "layout", "Heap tables: soa, aos, frames (only ktx in rows), flat (specialized SoA)") orelse .soa;
    const rows = b.option([]const Table, "rows", "Also store this table in rows (repeat for more tables)") orelse &.{};
    const heap = heapOptions(b, layout, rows);
    const bytecode = b.option(bool, "bytecode", "Compile unbounded evaluation to experimental register bytecode") orelse false;
    heap.addOption(bool, "bytecode", bytecode);
    const nursery = b.option(usize, "nursery", "Nursery size in bytes (default 1 MiB, 0 disables)") orelse 1024 * 1024;
    heap.addOption(usize, "nursery", nursery);
    const semanticProfile = b.option(
        bool,
        "semantic-profile",
        "Count evaluator operations in wisp-bench",
    ) orelse true;
    const wasiTarget = b.resolveTargetQuery(.{
        .cpu_arch = .wasm32,
        .os_tag = .wasi,
    });

    const boot = b.addExecutable(.{
        .name = "wisp-boot",
        .root_module = b.createModule(.{
            .root_source_file = b.path("boot.zig"),
            .target = b.graph.host,
            .optimize = optimize,
        }),
    });
    const bootRun = b.addRunArtifact(boot);
    bootRun.setCwd(b.path("."));
    b.step("boot-image", "Generate boot.core").dependOn(&bootRun.step);

    const nanoarrow = addNanoarrow(
        b,
        "nanoarrow",
        standardTarget,
        optimize,
        &.{"-std=c11"},
    );
    const nanoarrowWasi = addNanoarrow(
        b,
        "nanoarrow-wasi",
        wasiTarget,
        optimize,
        &.{
            "-std=c11",
            "-D_WASI_EMULATED_SIGNAL",
            "-DENODATA=120",
        },
    );

    const exe = b.addExecutable(.{
        .name = "wisp",
        .root_module = b.createModule(.{
            .root_source_file = b.path("main.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    exe.root_module.linkLibrary(nanoarrow);

    const benchmark = b.addExecutable(.{
        .name = "wisp-bench",
        .use_llvm = b.option(bool, "bench-llvm", "Force LLVM on or off for wisp-bench"),
        .root_module = b.createModule(.{
            .root_source_file = b.path("benchmark.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    const benchmarkOptions = b.addOptions();
    benchmarkOptions.addOption(bool, "heap_metrics", b.option(bool, "heap-metrics", "Measure GC pauses and hash the final tape") orelse false);
    benchmarkOptions.addOption(bool, "reserve_survivors", b.option(bool, "reserve-survivors", "Benchmark reserving the previous live set at GC") orelse false);
    benchmarkOptions.addOption(
        bool,
        "semantic_profile",
        semanticProfile,
    );
    benchmark.root_module.addOptions(
        "build_options",
        benchmarkOptions,
    );

    // A tape can corrupt its own heap. Give it neither WASI nor the
    // playground's browser bridge, and bound memory.grow in the module.
    const sandbox = b.addExecutable(.{
        .name = "sandbox",
        .root_module = b.createModule(.{
            .root_source_file = b.path("sandbox.zig"),
            .target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding }),
            .optimize = .safe,
            .strip = true,
        }),
    });
    sandbox.entry = .disabled;
    sandbox.max_memory = 128 * 1024 * 1024;
    sandbox.export_memory = true;
    sandbox.root_module.export_symbol_names = &.{
        "allocate", "restore", "has_entry",  "source", "result", "length", "written", "run_form", "play", "answer", "frame",
        "run_code", "supply",  "checkpoint", "locals",
    };
    sandbox.root_module.addOptions("heap_options", heapOptions(b, .soa, &.{}));
    b.installArtifact(sandbox);

    const wasmLib = b.addExecutable(.{
        .name = "wisp",
        .root_module = b.createModule(.{
            .root_source_file = b.path("wasm.zig"),
            .target = wasiTarget,
            .optimize = optimize,
        }),
    });

    wasmLib.entry = .disabled;
    wasmLib.root_module.linkLibrary(nanoarrowWasi);
    wasmLib.root_module.export_symbol_names = &[_][]const u8{
        "wisp_sys_t",
        "wisp_sys_nil",
        "wisp_sys_nah",
        "wisp_sys_zap",
        "wisp_sys_top",
        "wisp_arrow_ipc_check",
        "wisp_heap_init",
        "wisp_heap_deinit",
        "wisp_heap_tidy",
        "wisp_tape_size",
        "wisp_tape_write",
        "wisp_heap_from_tape",
        "wisp_read",
        "wisp_read_many",
        "wisp_eval",
        "wisp_run_init",
        "wisp_run_eval",
        "wisp_eval_step",
        "wisp_run_restart",
        "wisp_dat_init",
        "wisp_dat_read",
        "wisp_heap_load_v08",
        "wisp_heap_load_v32",
        "wisp_heap_load_tab_col",
        "wisp_heap_new_ext",
        "wisp_heap_v08_new",
        "wisp_heap_v32_new",
        "wisp_heap_get_ext_idx",
        "wisp_heap_free_pin",
        "wisp_heap_get_v08_ptr",
        "wisp_heap_get_v08_len",
        "wisp_heap_get_v32_ptr",
        "wisp_heap_get_v32_len",
        "wisp_heap_v08_len",
        "wisp_heap_v08_ptr",
        "wisp_heap_v32_len",
        "wisp_heap_v32_ptr",
        "wisp_heap_bytesize",
        "wisp_heap_era",
        "wisp_heap_table_len",
        "wisp_heap_package_count",
        "wisp_heap_pin_count",
        "wisp_heap_root_count",
        "wisp_alloc",
        "wisp_free_0",
        "wisp_free_n",
        "wisp_jet_name",
        "wisp_jet_name_len",
        "wisp_genkey",
        "wisp_tape_save",
        "wisp_call",
        "wisp_cons",
        "wisp_call_package_function",
        "wisp_intern_keyword",
    };

    const tests = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("repl.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });

    const testsPrty = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("sexp-prty.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });

    const testsArrow = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("arrow.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    testsArrow.root_module.linkLibrary(nanoarrow);
    const testsArrowRun = b.addRunArtifact(testsArrow);

    const hostTests = b.addTest(.{
        .filters = &.{"host:"},
        .root_module = b.createModule(.{
            .root_source_file = b.path("host-test.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    const hostTestsRun = b.addRunArtifact(hostTests);
    b.step("test-host", "Exercise the scheduler with a deterministic clock").dependOn(&hostTestsRun.step);

    const image = b.addExecutable(.{
        .name = "heap-image",
        .root_module = b.createModule(.{
            .root_source_file = b.path("heap-image.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    image.root_module.linkLibrary(nanoarrow);
    b.step("image-build", "Build the heap export experiment").dependOn(&b.addInstallArtifact(image, .{}).step);

    // Use one boot image. The browser ABI exposes writable column pointers.
    const columns = heapOptions(b, .soa, &.{});
    boot.root_module.addOptions("heap_options", columns);
    const wasmOptions = heapOptions(b, .soa, &.{});
    wasmOptions.addOption(bool, "bytecode", bytecode);
    wasmOptions.addOption(usize, "nursery", nursery);
    wasmLib.root_module.addOptions("heap_options", wasmOptions);
    for ([_]*std.Build.Step.Compile{ exe, benchmark, image, tests, testsPrty, testsArrow, hostTests }) |artifact|
        artifact.root_module.addOptions("heap_options", heap);

    if (!(b.option(bool, "reuse-boot", "Reuse existing boot.core for controlled comparisons") orelse false)) {
        for ([_]*std.Build.Step.Compile{ exe, benchmark, image, wasmLib, tests, testsPrty, hostTests }) |artifact|
            artifact.step.dependOn(&bootRun.step);
    }

    b.installArtifact(exe);
    b.step("native", "Build only the native Wisp CLI").dependOn(&b.addInstallArtifact(exe, .{}).step);
    b.installArtifact(wasmLib);

    const testStep = b.step("test", "Run unit tests");
    // Several Lisp tests write to stdout, which conflicts with Zig's test protocol.
    const runTests = std.Build.Step.Run.create(b, "run evaluator tests");
    runTests.addArtifactArg(tests);
    testStep.dependOn(&runTests.step);
    const pretty = b.addRunArtifact(exe);
    pretty.addArg("run");
    pretty.addFileArg(b.path("../etc/pretty.wisp"));
    testStep.dependOn(&pretty.step);
    testStep.dependOn(&testsArrowRun.step);
    testStep.dependOn(&hostTestsRun.step);
    const installTests = b.addInstallArtifact(tests, .{ .dest_sub_path = "heap-tests" });
    b.step("heap-test-build", "Install the standalone evaluator tests").dependOn(&installTests.step);

    const testPrtyStep = b.step("test-prty", "Run tests for Prty");
    testPrtyStep.dependOn(&testsPrty.step);

    const runCmd = b.addRunArtifact(exe);
    runCmd.step.dependOn(b.getInstallStep());
    runCmd.addPassthruArgs();

    const runStep = b.step("run", "Run the Wisp REPL");
    runStep.dependOn(&runCmd.step);

    const benchmarkCmd = b.addRunArtifact(benchmark);
    benchmarkCmd.addPassthruArgs();

    const benchmarkStep = b.step(
        "bench",
        "Run evaluator diagnostic benchmarks",
    );
    benchmarkStep.dependOn(&benchmarkCmd.step);

    const installBenchmark = b.addInstallArtifact(
        benchmark,
        .{},
    );
    const benchmarkBuildStep = b.step(
        "bench-build",
        "Build the evaluator benchmark executable",
    );
    benchmarkBuildStep.dependOn(&installBenchmark.step);

    const micro = b.addExecutable(.{
        .name = "heap-bench",
        .root_module = b.createModule(.{
            .root_source_file = b.path("heap-bench.zig"),
            .target = standardTarget,
            .optimize = optimize,
        }),
    });
    micro.root_module.addOptions("heap_options", heap);
    b.step("micro-build", "Build heap experiments").dependOn(&b.addInstallArtifact(micro, .{}).step);
}
