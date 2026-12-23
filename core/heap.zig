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
const assert = std.debug.assert;
const same = std.testing.expectEqual;

const Wisp = @import("./wisp.zig");
const Word = @import("./word.zig");
const Tidy = @import("./tidy.zig");
const Step = @import("./step.zig");
const Sexp = @import("./sexp.zig");
const Keys = @import("./keys.zig");
const Tape = @import("./tape.zig");
const Profile = @import("./profile.zig");
const Bytecode = @import("bytecode.zig");

const Tag = Word.Tag;
const Era = Word.Era;
const Ptr = Word.Ptr;

const ref = Word.ref;
const nil = Word.nil;
const nah = Word.nah;

/// Each pointer type has a set of columns.
pub fn ColEnum(comptime t: Tag) type {
    return switch (t) {
        .int, .sys, .chr, .jet, .pin => void,
        .duo => enum { car, cdr },
        .sym => enum { str, pkg, val, fun, dyn },
        .fun => enum { env, par, exp, sym, cnt },
        .mac => enum { env, par, exp, sym, cnt },
        .v08 => enum { idx, len },
        .v32 => enum { idx, len },
        .pkg => enum { nam, sym, use },
        .ktx => enum { hop, env, fun, acc, arg },
        .run => enum { exp, val, err, env, way, meta },
        .ext => enum { idx, val },
    };
}

/// These symbols are always interned and available for easy access
/// from the Zig code.
pub const Kwd = enum {
    QUOTE,
    BACKQUOTE,
    UNQUOTE,
    @"UNQUOTE-SPLICING",

    @"&REST",
    @"&BODY",
    @"&OPTIONAL",

    BINDING,
    COND,
    DEFUN,
    IF,
    FN,
    LET,
    DO,
    EVAL,

    EXP,
    VAL,

    ERROR,

    BOOLEAN,
    CHARACTER,
    CONS,
    CONTINUATION,
    EVALUATOR,
    EXTERNAL,
    FUNCTION,
    INTEGER,
    MACRO,
    NULL,
    PACKAGE,
    PIN,
    PROMPT,
    RESUME,
    STRING,
    SYMBOL,
    VECTOR,

    @"BAD-FIXNUM-DIVISION",
    @"BAD-MODULO",
    @"BOUNDS-ERROR",
    BUG,
    @"CONTINUATION-CALL-ERROR",
    @"END-OF-FILE",
    EXHAUSTED,
    @"FIXNUM-OVERFLOW",
    @"INVALID-ARGUMENT-COUNT",
    @"INVALID-CALLEE",
    @"BUILTIN-FAILURE",
    @"LOW-LEVEL-ERROR",
    @"PACKAGE-ERROR",
    @"PROGRAM-ERROR",
    @"PROMPT-TAG-MISSING",
    @"TYPE-MISMATCH",
    @"UNBOUND-VARIABLE",
    @"UNDEFINED-FUNCTION",
    @"UNDEFINED-PACKAGE",
    @"UNHANDLED-ERROR",
};

/// The orb is the vat's allocator.  All Lisp values reside in memory
/// granted from the orb.
pub const Orb = std.mem.Allocator;

/// A vat uses a single growing byte array for all its string data.
pub const V08 = std.ArrayList(u8);

/// A vat uses a single growing word array for all its vector data.
pub const V32 = struct {
    list: std.ArrayList(u32) = .empty,
    scan: u32 = 0,
};

/// Zig errors are used for escaping from errors in the evaluator, but
/// they're just enums.  Lisp conditions are rows in the vat.  So the
/// step function can always fail, and when it fails, it stores its
/// err in the job.
pub const Oof = error{
    Ugh,
    Bug,
    Err,
    @"SEVERE-GARBAGE-COLLECTION-BUG",
};

pub fn badPointerTag() !void {
    @breakpoint();
    return error.UnexpectedPointerTag;
}

pub fn Row(comptime tag: Tag) type {
    return std.enums.EnumFieldStruct(ColEnum(tag), u32, null);
}

pub fn Col(comptime tag: Tag) type {
    return Tab(tag).Field;
}

// Match MultiArrayList's growth, alignment and allocate-copy-free policy.
// ArrayList would use a different growth factor and may remap in place.
fn Storage(comptime T: type, comptime rows: bool) type {
    return struct {
        const Field = std.MultiArrayList(T).Field;
        const fields = std.meta.tags(Field);

        data: []T = &.{},
        len: usize = 0,

        // All Wisp fields are u32. The flat control uses the same backing
        // allocation as rows, but addresses field j at j * capacity.
        pub inline fn items(self: @This(), comptime field: Field) []u32 {
            comptime std.debug.assert(!rows and @sizeOf(T) == 4 * fields.len);
            const words: [*]u32 = @ptrCast(self.data.ptr);
            return (words + self.data.len * @backingInt(field))[0..self.len];
        }

        pub fn ensureTotalCapacity(self: *@This(), orb: Orb, minimum: usize) !void {
            if (self.data.len >= minimum) return;
            const data = try orb.alloc(T, std.MultiArrayList(T).growCapacity(minimum));
            const next = @This(){ .data = data, .len = self.len };
            if (rows) {
                @memcpy(data[0..self.len], self.data[0..self.len]);
            } else inline for (fields) |field| {
                @memcpy(next.items(field), self.items(field));
            }
            orb.free(self.data);
            self.* = next;
        }

        pub fn append(self: *@This(), orb: Orb, value: T) !void {
            try self.ensureTotalCapacity(orb, self.len + 1);
            self.len += 1;
            self.set(self.len - 1, value);
        }

        pub fn get(self: @This(), i: usize) T {
            if (rows) return self.data[0..self.len][i];
            var value: T = undefined;
            inline for (fields) |f| @field(value, @tagName(f)) = self.items(f)[i];
            return value;
        }

        pub fn set(self: @This(), i: usize, value: T) void {
            if (rows) {
                self.data[0..self.len][i] = value;
            } else inline for (fields) |f| {
                self.items(f)[i] = @field(value, @tagName(f));
            }
        }

        pub fn deinit(self: *@This(), orb: Orb) void {
            orb.free(self.data);
            self.* = undefined;
        }
    };
}

pub fn Tab(comptime tag: Tag) type {
    return struct {
        const This = @This();
        const options = @import("heap_options");
        pub const rows = options.row_mask & (@as(u32, 1) << @backingInt(tag)) != 0;
        const custom = rows or options.direct_columns;

        pub const Field = std.MultiArrayList(Row(tag)).Field;

        scan: Ptr.Idx = 0,
        list: if (custom) Storage(Row(tag), rows) else std.MultiArrayList(Row(tag)) = .{},

        pub fn new(tab: *This, orb: Orb, era: Era, row: Row(tag)) !u32 {
            const len = tab.list.len;

            // if (len > 0 and @mod(len, 100_000) == 0) {
            //     const bytes = @sizeOf(Row(tag)) * len;
            //     std.log.info("tag {s} has {d}K rows, ~{d} KB", .{
            //         @tagName(tag),
            //         len / 1000,
            //         bytes / 1024,
            //     });
            // }

            try tab.list.append(orb, row);
            const idx = @as(u26, @intCast(len));
            return Ptr.make(tag, idx, era).word();
        }

        pub fn get(tab: This, era: Era, ptr: u32) !Row(tag) {
            const p = Ptr.from(ptr);
            if (p.tag != tag) try badPointerTag();

            if (p.era != era) {
                @breakpoint();
                return Oof.@"SEVERE-GARBAGE-COLLECTION-BUG";
            }

            return tab.list.get(p.idx);
        }

        pub fn col(tab: This, comptime c: Col(tag)) []u32 {
            return tab.list.items(c);
        }

        pub inline fn cell(tab: This, comptime c: Field, i: usize) *u32 {
            if (rows) return &@field(tab.list.data[0..tab.list.len][i], @tagName(c));
            return &tab.col(c)[i];
        }

        pub fn capacity(tab: This) usize {
            return if (custom) tab.list.data.len else tab.list.capacity;
        }

        pub fn columnView(tab: This, arena: Orb, comptime c: Field) ![]const u32 {
            if (!rows) return tab.col(c);
            const values = try arena.alloc(u32, tab.list.len);
            for (values, 0..) |*v, i| v.* = tab.cell(c, i).*;
            return values;
        }

        pub fn bytesize(tab: This) usize {
            return tab.list.len * @sizeOf(Row(tag));
        }
    };
}

pub const Vat = struct {
    duo: Tab(.duo) = .{},
    sym: Tab(.sym) = .{},
    fun: Tab(.fun) = .{},
    mac: Tab(.mac) = .{},
    v32: Tab(.v32) = .{},
    v08: Tab(.v08) = .{},
    pkg: Tab(.pkg) = .{},
    run: Tab(.run) = .{},
    ktx: Tab(.ktx) = .{},
    ext: Tab(.ext) = .{},

    pub fn bytesize(vat: Vat) usize {
        var n: usize = 0;
        inline for (comptime std.meta.fieldNames(Vat)) |name| {
            n += @field(vat, name).bytesize();
        }
        return n;
    }
};

fn S32(comptime t: type) type {
    return std.enums.EnumFieldStruct(t, u32, 0);
}

pub const MsgTag = enum(u8) {
    new,
    put,
    set,
    v08,
    v32,
    era,
    pkg,
    rnd,
};

pub const CommonStrings = packed struct(u64) {
    NIL: u32,
    T: u32,
};

pub const Heap = struct {
    orb: Orb,
    cap: std.Io,
    era: Era = .e0,
    vat: Vat = .{},
    v08: V08 = .empty,
    v32: V32 = .{},

    kwd: S32(Kwd) = .{},

    base: u32,
    keywordPackage: u32,
    keyPackage: u32,

    commonStrings: CommonStrings = undefined,

    pkg: u32,
    pkgmap: std.StringArrayHashMapUnmanaged(u32) = .{},

    pins: std.AutoArrayHashMapUnmanaged(u27, u32) = .{},
    nextPinId: u27 = 1,

    roots: std.ArrayList(*u32) = .empty,
    // Borrowed from the service owner. Null for ordinary CLI heaps.
    service: ?*Service = null,
    // A Lisp driver borrows the heap only until the next collection point.
    driving: ?*Step.Slice = null,
    // Host storage only. Never a tape field or a source of GC roots.
    code: if (compiled) ?*Bytecode.Cache else void = if (compiled) null else {},

    // Every frame below this allocation watermark may be shared
    // by a captured context. Freeze in O(1), copy on first write.
    frozen_ktx: usize = 0,
    please_tidy: bool = false,
    inhibit_gc: bool = false,
    allocated: usize = 0,
    gc_budget: usize = min_budget,
    generation: if (nursery != 0) Generation else void = if (nursery != 0) .{} else {},

    const min_budget = 1024 * 1024;
    const options = @import("heap_options");
    pub const compiled = @hasDecl(options, "bytecode") and options.bytecode;
    pub const nursery = if (@hasDecl(options, "nursery")) options.nursery else 0;

    pub const Service = struct {
        // Unlike public pins these cannot be released by Lisp or restored
        // from a tape.
        roots: []u32,
        max_bytes: usize,
        // Another thread publishes the time. Comparing it with the owner's
        // private deadline means a late signal can only stop its own turn.
        clock: std.atomic.Value(i64) = .init(0),
        deadline: i64 = std.math.maxInt(i64),

        // The owner alone spends the slice. Other threads only announce work.
        queued: std.atomic.Value(usize) = .init(0),
        remaining: usize = quantum,

        pub const quantum = 2048;

        pub inline fn check(service: *const Service) error{Interrupted}!void {
            // Wasm has no services, and its baseline has no 64-bit atomics.
            if (comptime @import("builtin").cpu.arch.isWasm()) return;
            if (service.clock.load(.monotonic) >= service.deadline) return error.Interrupted;
        }

        pub inline fn shouldYield(service: *Service) bool {
            if (service.queued.load(.monotonic) == 0) return false;
            // Leave the counter at zero through a bytecode exit so the
            // source loop yields before it runs the selected callee.
            if (service.remaining == 0) return true;
            service.remaining -= 1;
            return false;
        }
    };

    const Generation = struct {
        remembered: std.AutoArrayHashMapUnmanaged(u32, void) = .{},
        promotion_budget: usize = 0,
    };

    pub fn resetPressure(heap: *Heap) void {
        heap.allocated = 0;
        heap.gc_budget = @max(min_budget, heap.bytesize());
        if (nursery != 0) {
            // A tape has no generation metadata. Treat every loaded row as old.
            inline for (Wisp.pointerTags) |tag| {
                const t = heap.tab(tag);
                t.scan = @intCast(t.list.len);
            }
            heap.v32.scan = @intCast(heap.v32.list.items.len);
            heap.generation.promotion_budget = heap.gc_budget;
            heap.gc_budget = nursery;
        }
    }

    inline fn remember(heap: *Heap, comptime tag: Tag, owner: u32) !void {
        if (nursery != 0 and ref(owner) < heap.tab(tag).scan)
            try heap.generation.remembered.put(heap.orb, owner, {});
    }

    pub inline fn needsCollection(heap: *const Heap) bool {
        return heap.allocated >= heap.gc_budget and !heap.inhibit_gc;
    }

    pub fn fromEmbeddedCore(orb: Orb, cap: std.Io) !Heap {
        return try Tape.loadFromMemory(orb, cap, @embedFile("boot.core"));
    }

    pub fn init(orb: Orb, cap: std.Io, era: Era) !Heap {
        var heap = Heap{
            .orb = orb,
            .cap = cap,
            .era = era,
            .base = nil,
            .keywordPackage = nil,
            .keyPackage = nil,
            .pkg = nil,
        };

        heap.base = try heap.defpackage(
            try heap.newv08("WISP"),
            nil,
        );

        heap.keywordPackage = try heap.defpackage(
            try heap.newv08("KEYWORD"),
            nil,
        );

        heap.keyPackage = try heap.defpackage(
            try heap.newv08("KEY"),
            nil,
        );

        heap.pkg = heap.base;

        // Make symbols in WISP for the keyword cache.
        inline for (comptime std.meta.fieldNames(Kwd)) |name| {
            const sym = try heap.intern(name, heap.base);
            @field(heap.kwd, name) = sym;
        }

        inline for (comptime std.meta.fieldNames(CommonStrings)) |name| {
            const v08 = try heap.newv08(name);
            @field(heap.commonStrings, name) = v08;
        }

        return heap;
    }

    pub fn defpackage(heap: *Heap, nam: u32, use: u32) !u32 {
        const pkg = try heap.new(.pkg, .{
            .nam = nam,
            .sym = nil,
            .use = use,
        });

        const str = try heap.orb.dupe(u8, try heap.v08slice(nam));

        try heap.pkgmap.putNoClobber(heap.orb, str, pkg);

        return pkg;
    }

    pub fn load(heap: *Heap, str: []const u8) !u32 {
        var result = nil;

        var buf: [512]u8 = undefined;
        var tmp = std.heap.BufferFirstAllocator.init(&buf, heap.orb);
        var byteread = std.Io.Reader.fixed(str);
        var sexpread = Sexp.makeReader(
            heap,
            tmp.allocator(),
            &byteread,
        );

        while (try sexpread.readValueOrEOF()) |form| {
            var run = Step.initRun(form);

            var form_ = form;
            try heap.roots.append(heap.orb, &form_);
            defer _ = heap.roots.pop();

            result = Step.evaluate(heap, &run, 0) catch |e| {
                try Sexp.warn("failed", heap, form_);
                try Sexp.warn("condition", heap, run.err);
                try Sexp.warn("context", heap, run.way);
                return e;
            };
        }

        var roots: [1]*u32 = .{&result};
        try Tidy.gc(heap, &roots);

        return result;
    }

    pub fn cookBase(heap: *Heap) !void {
        _ = try heap.load(@embedFile("./lisp/base.wisp"));
        _ = try heap.load(@embedFile("./lisp/sequence.wisp"));
        _ = try heap.load(@embedFile("./lisp/places.wisp"));
        _ = try heap.load(@embedFile("./lisp/control.wisp"));
        _ = try heap.load(@embedFile("./lisp/text.wisp"));
        _ = try heap.load(@embedFile("./lisp/engine.wisp"));
        _ = try heap.load(@embedFile("./lisp/deck.wisp"));
        _ = try heap.load(@embedFile("./lisp/game.wisp"));
        _ = try heap.load(@embedFile("./lisp/decision.wisp"));
    }

    pub fn cookRepl(heap: *Heap) !void {
        _ = try heap.load(@embedFile("./lisp/repl.wisp"));
    }

    pub fn cookTest(heap: *Heap) !void {
        _ = try heap.load(@embedFile("./lisp/sequence-test.wisp"));
        _ = try heap.load(@embedFile("./lisp/places-test.wisp"));
        _ = try heap.load(@embedFile("./lisp/test.wisp"));
    }

    fn initvar(heap: *Heap, txt: []const u8, val: u32) !void {
        const sym = try heap.intern(txt, heap.base);
        try heap.set(.sym, .val, sym, val);
    }

    pub fn discardCode(heap: *Heap) void {
        if (compiled) {
            const cache = heap.code orelse return;
            cache.arena.deinit();
            heap.orb.destroy(cache);
            heap.code = null;
        }
    }

    pub fn deinit(heap: *Heap) void {
        heap.discardCode();
        if (nursery != 0) heap.generation.remembered.deinit(heap.orb);
        heap.v08.deinit(heap.orb);
        heap.v32.list.deinit(heap.orb);

        for (heap.pkgmap.keys()) |key| {
            heap.orb.free(key);
        }

        heap.pkgmap.deinit(heap.orb);

        inline for (comptime std.meta.fieldNames(Vat)) |name| {
            @field(heap.vat, name).list.deinit(heap.orb);
        }

        heap.pins.deinit(heap.orb);
        heap.roots.deinit(heap.orb);
    }

    pub fn bytesize(heap: Heap) usize {
        var bytes = heap.v08.items.len;
        bytes += heap.v32.list.items.len * 4;
        bytes += heap.vat.bytesize();
        return bytes;
    }

    pub fn tab(heap: *Heap, comptime tag: Tag) *Tab(tag) {
        return &@field(heap.vat, @tagName(tag));
    }

    pub fn new(heap: *Heap, comptime tag: Tag, data: Row(tag)) !u32 {
        Profile.recordAllocation(tag);
        const ptr = try heap.tab(tag).new(heap.orb, heap.era, data);
        heap.allocated += @sizeOf(Row(tag));
        return ptr;
    }

    pub fn copy(heap: *Heap, comptime tag: Tag, ptr: u32) !u32 {
        // A shallow copy may alias an older payload. Let a full collection
        // separate the two before dividing the word buffer into generations.
        if (nursery != 0 and tag == .v32) heap.generation.promotion_budget = 0;
        return heap.new(tag, try heap.row(tag, ptr));
    }

    pub fn cons(heap: *Heap, car: u32, cdr: u32) !u32 {
        return heap.new(.duo, .{ .car = car, .cdr = cdr });
    }

    pub fn copyAny(heap: *Heap, x: u32) !u32 {
        return switch (Wisp.tagOf(x)) {
            .int, .chr, .sys, .jet, .pin => x,
            .sym => heap.copy(.sym, x),
            .duo => heap.copy(.duo, x),
            .fun => heap.copy(.fun, x),
            .mac => heap.copy(.mac, x),
            .v32 => heap.copy(.v32, x),
            .v08 => heap.copy(.v08, x),
            .pkg => heap.copy(.pkg, x),
            .run => heap.copy(.run, x),
            .ktx => heap.copy(.ktx, x),
            .ext => heap.copy(.ext, x),
        };
    }

    pub fn row(heap: *Heap, comptime tag: Tag, ptr: u32) !Row(tag) {
        if (Wisp.tagOf(ptr) != tag)
            try badPointerTag();

        return heap.tab(tag).get(heap.era, ptr);
    }

    pub fn col(
        heap: *Heap,
        comptime tag: Tag,
        comptime c: Col(tag),
    ) []u32 {
        heap.beforeWrite(tag, c);
        if (nursery != 0) heap.generation.promotion_budget = 0;
        return heap.tab(tag).col(c);
    }

    pub fn get(
        heap: *Heap,
        comptime tag: Tag,
        comptime c: Col(tag),
        p: u32,
    ) !u32 {
        if (Wisp.tagOf(p) != tag)
            try badPointerTag();

        return heap.tab(tag).cell(c, ref(p)).*;
    }

    pub fn getptr(
        heap: *Heap,
        comptime tag: Tag,
        comptime c: Col(tag),
        p: u32,
    ) !*u32 {
        if (Wisp.tagOf(p) != tag)
            try badPointerTag();

        heap.beforeWrite(tag, c);
        if (comptime !isCounter(tag, c)) try heap.remember(tag, p);
        return heap.tab(tag).cell(c, ref(p));
    }

    // Any pair can be executable source. Global values, lexical slots and
    // call counters are read at run time, not baked into instructions.
    inline fn beforeWrite(heap: *Heap, comptime tag: Tag, comptime c: Col(tag)) void {
        if (comptime compiled and switch (tag) {
            .duo => true,
            .sym => c == .fun or c == .pkg,
            .fun => c == .par or c == .exp or c == .env,
            else => false,
        }) heap.invalidateCode();
    }

    fn invalidateCode(heap: *Heap) void {
        if (compiled) {
            const cache = heap.code orelse return;
            if (cache.program != null) cache.reset();
        }
    }

    fn isCounter(comptime tag: Tag, comptime c: Col(tag)) bool {
        return (tag == .fun or tag == .mac) and c == .cnt;
    }

    pub fn set(
        heap: *Heap,
        comptime tag: Tag,
        comptime c: Col(tag),
        p: u32,
        v: u32,
    ) !void {
        (try heap.getptr(tag, c, p)).* = v;
    }

    pub fn put(
        heap: *Heap,
        comptime tag: Tag,
        ptr: u32,
        val: Row(tag),
    ) !void {
        if (Wisp.tagOf(ptr) != tag)
            try badPointerTag();

        if (tag == .duo or tag == .sym or tag == .fun) heap.invalidateCode();
        try heap.remember(tag, ptr);
        heap.tab(tag).list.set(ref(ptr), val);
    }

    pub fn newv08(heap: *Heap, dat: []const u8) !u32 {
        const result = try heap.allocv08(dat.len);
        @memcpy(result.bytes, dat);
        return result.ptr;
    }

    pub fn allocv08(heap: *Heap, len: usize) !struct { ptr: u32, bytes: []u8 } {
        Profile.recordV08Bytes(len);
        const idx = heap.v08.items.len;
        const bytes = try heap.v08.addManyAsSlice(heap.orb, len);
        heap.allocated += len;
        const ptr = try heap.new(.v08, .{
            .idx = @intCast(idx),
            .len = @intCast(len),
        });
        return .{ .ptr = ptr, .bytes = bytes };
    }

    pub fn emptyv32(heap: *Heap) !u32 {
        return heap.new(.v32, .{ .idx = 0, .len = 0 });
    }

    pub fn newv32(heap: *Heap, dat: []const u32) !u32 {
        Profile.recordV32Words(dat.len);
        for (dat) |x| {
            if (x == 0xaaaaaaaa) {
                unreachable;
            }
        }

        try heap.v32.list.appendSlice(heap.orb, dat);
        heap.allocated += dat.len * 4;
        return heap.new(.v32, .{
            .idx = @intCast(heap.v32.list.items.len - dat.len),
            .len = @intCast(dat.len),
        });
    }

    pub fn filledv32(heap: *Heap, len: usize, value: u32) !u32 {
        Profile.recordV32Words(len);
        const idx = heap.v32.list.items.len;
        try heap.v32.list.appendNTimes(heap.orb, value, len);
        heap.allocated += len * 4;
        return heap.new(.v32, .{
            .idx = @intCast(idx),
            .len = @intCast(len),
        });
    }

    pub fn freezeContinuations(heap: *Heap) void {
        heap.frozen_ktx = heap.tab(.ktx).list.len;
    }

    pub fn clonev32(heap: *Heap, ptr: u32) !u32 {
        const vector = try heap.row(.v32, ptr);
        try heap.v32.list.ensureUnusedCapacity(heap.orb, vector.len);
        const items = heap.v32.list.items[vector.idx .. vector.idx + vector.len];
        const idx = heap.v32.list.items.len;
        heap.v32.list.appendSliceAssumeCapacity(items);
        Profile.recordV32Words(vector.len);
        heap.allocated += vector.len * 4;
        return heap.new(.v32, .{ .idx = @intCast(idx), .len = vector.len });
    }

    // Called only when executing a frozen frame that will change.
    // Lexical environments are shared store; argument vectors are
    // private control state and must become writable with the frame.
    pub fn copyContinuationFrame(heap: *Heap, ptr: u32) !u32 {
        var frame = try heap.row(.ktx, ptr);
        const tag = Wisp.tagOf(frame.fun);
        if ((tag == .fun or tag == .jet) and Wisp.tagOf(frame.acc) == .v32)
            frame.acc = try heap.clonev32(frame.acc);
        return heap.new(.ktx, frame);
    }

    pub fn v08slice(heap: *Heap, ptr: u32) ![]const u8 {
        const str = try heap.row(.v08, ptr);
        return heap.v08.items[str.idx .. str.idx + str.len];
    }

    pub fn v32slice(heap: *Heap, ptr: u32) ![]u32 {
        try heap.remember(.v32, ptr);
        return heap.vectorWords(ptr);
    }

    pub fn v32view(heap: *Heap, ptr: u32) ![]const u32 {
        return heap.vectorWords(ptr);
    }

    fn vectorWords(heap: *Heap, ptr: u32) ![]u32 {
        const str = try heap.row(.v32, ptr);
        return heap.v32.list.items[str.idx .. str.idx + str.len];
    }

    pub fn newSymbol(heap: *Heap, txt: []const u8, pkg: u32) !u32 {
        return try heap.new(.sym, .{
            .str = try heap.newv08(txt),
            .val = nah,
            .pkg = pkg,
            .fun = nil,
            .dyn = nil,
        });
    }

    fn findSymbol(heap: *Heap, txt: []const u8, pkgptr: u32) !?u32 {
        const pkg = try heap.row(.pkg, pkgptr);
        var duoptr = pkg.sym;

        while (duoptr != nil) {
            const duo = try heap.row(.duo, duoptr);
            const strptr = heap.vat.sym.cell(.str, Ptr.from(duo.car).idx).*;
            if (std.mem.eql(u8, txt, try heap.v08slice(strptr))) {
                return duo.car;
            } else {
                duoptr = duo.cdr;
            }
        }

        return null;
    }

    fn findSymbolInPackages(heap: *Heap, txt: []const u8, pkgs: u32) !?u32 {
        var duoptr = pkgs;
        while (duoptr != nil) {
            const duo = try heap.row(.duo, duoptr);
            if (try heap.findSymbol(txt, duo.car)) |sym| {
                return sym;
            } else {
                duoptr = duo.cdr;
            }
        }
        return null;
    }

    pub fn intern(heap: *Heap, txt: []const u8, pkgptr: u32) !u32 {
        if (pkgptr == heap.base) {
            if (std.mem.eql(u8, txt, "NIL")) {
                return nil;
            } else if (std.mem.eql(u8, txt, "T")) {
                return Wisp.t;
            }
        }

        const pkg = try heap.row(.pkg, pkgptr);

        if (try heap.findSymbol(txt, pkgptr)) |sym| {
            return sym;
        } else if (try heap.findSymbolInPackages(txt, pkg.use)) |sym| {
            return sym;
        } else {
            const sym = try heap.newSymbol(txt, pkgptr);
            try heap.set(.pkg, .sym, pkgptr, try heap.cons(sym, pkg.sym));
            return sym;
        }
    }

    pub fn genkey(heap: *Heap) !u32 {
        const key = if (@hasDecl(@import("root"), "wisp_sandbox")) blk: {
            // Macro expansion needs fresh symbols even without time or entropy.
            // An earlier sandbox session may have saved keys in this tape.
            while (true) {
                const candidate = @import("root").nextKey();
                if (try heap.findSymbol(&candidate.toZB32(), heap.keyPackage) == null) break :blk candidate;
            }
        } else Keys.generate(heap.cap);
        const sym = try heap.intern(
            &key.toZB32(),
            heap.keyPackage,
        );

        try heap.set(.sym, .val, sym, sym);
        return sym;
    }

    pub fn symstrslice(heap: *Heap, sym: u32) ![]const u8 {
        const str = try heap.get(.sym, .str, sym);
        return try heap.v08slice(str);
    }

    pub fn newPin(heap: *Heap, val: u32) !u32 {
        try heap.pins.put(heap.orb, heap.nextPinId, val);
        defer heap.nextPinId += 1;
        return Wisp.Imm.make(.pin, heap.nextPinId).word();
    }

    pub fn releasePin(heap: *Heap, pin: u32) void {
        _ = heap.pins.swapRemove(Wisp.Imm.from(pin).idx);
    }
};

pub fn list(heap: *Heap, xs: anytype) !u32 {
    var cur = nil;
    var i: u32 = @intCast(xs.len);
    while (i >= 1) : (i -= 1) {
        const x = xs[i - 1];
        cur = try heap.cons(x, cur);
    }
    return cur;
}

pub fn length(heap: *Heap, x: u32) !u32 {
    var cur = x;
    var i: u32 = 0;
    while (cur != nil) : (i += 1) {
        cur = try heap.get(.duo, .cdr, cur);
    }

    return i;
}

pub fn listItemsIntoSlice(heap: *Heap, x: u32, dst: []u32) !void {
    var cur = x;
    var i: u32 = 0;
    while (cur != nil) : (i += 1) {
        dst[i] = try heap.get(.duo, .car, cur);
        cur = try heap.get(.duo, .cdr, cur);
    }
}

test "heap" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();
}

test "list length" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    try same(
        @as(u32, 3),
        try length(&heap, try list(&heap, [_]u32{ 1, 2, 3 })),
    );
}
