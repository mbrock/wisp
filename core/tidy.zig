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

const Tidy = @This();

old: *Wisp.Heap,
new: Wisp.Heap,
minor: bool = false,
restoring: bool = false,

const std = @import("std");

const Wisp = @import("./wisp.zig");
const Step = @import("./step.zig");
const Sexp = @import("./sexp.zig");
const Profile = @import("./profile.zig");

const Heap = Wisp.Heap;
const Col = Wisp.Col;
const Era = Wisp.Era;
const Ptr = Wisp.Ptr;
const Row = Wisp.Row;
const Tab = Wisp.Tab;
const Tag = Wisp.Tag;

pub fn gc(heap: *Heap, roots: []*u32) !void {
    const started = if (comptime Profile.enabled)
        Profile.beginGc(heap.cap, heap.bytesize())
    else
        0;
    defer {
        if (comptime Profile.enabled) Profile.leaveGc();
    }

    var this = try init(heap);
    try this.root();

    for (roots) |x| {
        try this.move(x);
    }

    try this.scan();
    heap.* = this.done();
    if (comptime Profile.enabled) {
        Profile.finishGc(heap.cap, started, heap.bytesize());
    }
}

pub fn init(old: *Heap) !Tidy {
    return Tidy{
        .old = old,
        .new = Heap{
            .era = old.era.flip(),
            .orb = old.orb,
            .cap = old.cap,
            .kwd = old.kwd,
            .commonStrings = old.commonStrings,
            .base = old.base,
            .keywordPackage = old.keywordPackage,
            .keyPackage = old.keyPackage,
            .pkg = old.pkg,
            .pkgmap = old.pkgmap,
            .roots = old.roots,
            .service = old.service,
            .pins = old.pins,
            .nextPinId = old.nextPinId,
        },
    };
}

const JS = struct {
    extern "dom" fn release(x: u32) void;
};

pub fn done(tidy: *Tidy) Heap {
    // A minor discards just the suffix. Release its unreachable JS handles
    // before promotion overwrites them. Forwarded rows have a zap marker.
    if (comptime Wisp.browser) {
        const ext = tidy.old.tab(.ext);
        const start = if (tidy.minor) ext.scan else 0;
        for (ext.col(.idx)[start..]) |idx| {
            if (idx != Wisp.zap) JS.release(idx);
        }
    }
    if (Heap.nursery != 0 and tidy.minor) return tidy.promote();
    std.log.debug(";; gc era {any}", .{tidy.new.era});
    tidy.old.pkgmap = .{};
    tidy.old.roots = .empty;
    tidy.old.pins = .{};

    tidy.old.deinit();
    // Compaction changes frame indices. Conservatively freeze all
    // survivors, including frames reachable from captured contexts.
    tidy.new.freezeContinuations();
    tidy.new.resetPressure();
    return tidy.new;
}

// A minor collection copies only surviving suffixes to scratch tables.
// Install them over the now-dead suffixes without moving any old row or
// growing a table. The next allocation reuses the space left behind.
fn promote(tidy: *Tidy) Heap {
    const h = tidy.old;
    // Dead young indices can be reused even though the era did not flip.
    h.discardCode();
    const young = &tidy.new;
    const bytes = young.allocated;
    if (Profile.time_gc) {
        Profile.stats.minor_count += 1;
        Profile.stats.promoted_bytes += bytes;
    }
    inline for (Wisp.pointerTags) |tag| {
        const dst = h.tab(tag);
        const src = young.tab(tag);
        const end = dst.scan + src.list.len;
        std.debug.assert(end <= dst.list.len);
        for (0..src.list.len) |i| {
            var row = src.list.get(i);
            if (tag == .v32) row.idx += h.v32.scan;
            dst.list.set(dst.scan + i, row);
        }
        dst.list.len = end;
        dst.scan = @intCast(end);
        src.list.deinit(young.orb);
    }
    const words = &h.v32.list;
    const end = h.v32.scan + young.v32.list.items.len;
    @memcpy(words.items[h.v32.scan..end], young.v32.list.items);
    words.items.len = end;
    h.v32.scan = @intCast(end);
    young.v32.list.deinit(young.orb);

    young.orb = h.orb;
    young.vat = h.vat;
    // Minors keep offsets into the shared byte pool. Only a full trace
    // sees all live strings and can discard the rest of the pool.
    young.v08 = h.v08;
    young.v32 = h.v32;
    young.era = h.era;
    young.generation = h.generation;
    young.generation.remembered.clearRetainingCapacity();
    // Charge at least 1/32 of allocation even when nothing survives. Dead
    // old graphs then get collected without penalizing small nurseries.
    young.generation.promotion_budget -|= @max(bytes, 1, h.allocated / 32);
    young.allocated = 0;
    young.gc_budget = Heap.nursery;
    young.freezeContinuations();
    return young.*;
}

pub fn remembered(tidy: *Tidy) !void {
    const h = tidy.old;
    for (h.generation.remembered.keys()) |owner| {
        switch (Wisp.tagOf(owner)) {
            .v32 => {
                const row = try h.row(.v32, owner);
                for (h.v32.list.items[row.idx..][0..row.len]) |*x| try tidy.move(x);
            },
            inline .duo, .ktx, .sym, .pkg, .fun, .mac, .run, .ext => |tag| {
                const tab = h.tab(tag);
                inline for (comptime std.meta.tags(Col(tag))) |field|
                    try tidy.move(tab.cell(field, Wisp.ref(owner)));
            },
            .v08 => {},
            else => unreachable,
        }
    }
}

pub fn root(tidy: *Tidy) !void {
    try tidy.move(&tidy.new.base);
    try tidy.move(&tidy.new.keywordPackage);
    try tidy.move(&tidy.new.keyPackage);
    try tidy.move(&tidy.new.pkg);

    inline for (comptime std.meta.fieldNames(@TypeOf(tidy.new.kwd))) |name| {
        try tidy.move(&@field(tidy.new.kwd, name));
    }

    inline for (comptime std.meta.fieldNames(@TypeOf(tidy.new.commonStrings))) |name| {
        try tidy.move(&@field(tidy.new.commonStrings, name));
    }

    for (tidy.new.pkgmap.entries.items(.value)) |*pkg| {
        try tidy.move(pkg);
    }

    for (tidy.new.pins.entries.items(.value)) |*val| {
        try tidy.move(val);
    }
    if (tidy.new.service) |service| {
        for (service.roots) |*val| try tidy.move(val);
    }
}

/// We use an `anytype` because the pointer might have some
/// specific alignment.
pub fn move(tidy: *Tidy, x: anytype) !void {
    // Roots can alias (notably shared bytecode recipes). Leave a forwarded
    // root in the opposite era until every root has been visited once.
    if (Heap.nursery != 0 and tidy.restoring) {
        if (isPointer(x.*)) x.* = tidy.originalEra(x.*);
    } else x.* = try tidy.copy(x.*);
}

inline fn originalEra(tidy: *Tidy, x: u32) u32 {
    return (x & ~@as(u32, 1)) | @backingInt(tidy.old.era);
}

// Each copied field is visited exactly once, so it can use its final era now.
inline fn forward(tidy: *Tidy, x: u32) !u32 {
    const moved = try tidy.copy(x);
    return if (Heap.nursery != 0 and tidy.minor) tidy.originalEra(moved) else moved;
}

fn copy(tidy: *Tidy, x: u32) !u32 {
    return switch (Wisp.tagOf(x)) {
        .int, .chr, .sys, .jet, .pin => x,
        .sym => tidy.push(.sym, x),
        .duo => tidy.push(.duo, x),
        .fun => tidy.push(.fun, x),
        .mac => tidy.push(.mac, x),
        .v32 => tidy.push(.v32, x),
        .v08 => tidy.push(.v08, x),
        .pkg => tidy.push(.pkg, x),
        .run => tidy.push(.run, x),
        .ktx => tidy.push(.ktx, x),
        .ext => tidy.push(.ext, x),
    };
}

fn push(tidy: *Tidy, comptime tag: Tag, x: u32) !u32 {
    const ptr = Ptr.from(x);
    if (ptr.era == tidy.new.era) return x;

    const tab = tidy.old.tab(tag);
    if (Heap.nursery != 0 and tidy.minor and ptr.idx < tab.scan) return x;
    const c0 = tab.cell(@fromBackingInt(@intCast(0)), ptr.idx);
    const c1 = tab.cell(@fromBackingInt(@intCast(1)), ptr.idx);

    if (c0.* == Wisp.zap) return c1.*;

    var new = if (tag == .v32)
        try tidy.new.newv32(try tidy.old.v32view(x))
    else if (tag == .v08 and !tidy.minor)
        try tidy.new.newv08(try tidy.old.v08slice(x))
    else
        try tidy.new.new(tag, try tidy.old.row(tag, x));
    if (Heap.nursery != 0 and tidy.minor)
        new = Ptr.make(tag, tab.scan + Wisp.ref(new), tidy.new.era).word();

    c0.* = Wisp.zap;
    c1.* = new;

    return new;
}

pub fn scan(tidy: *Tidy) !void {
    while (!tidy.calm()) {
        inline for (Wisp.pointerTags) |tag| {
            try tidy.pull(tag);
        }

        try tidy.pullV32();
    }
}

fn calm(tidy: *Tidy) bool {
    var r = true;

    inline for (Wisp.pointerTags) |tag| {
        if (tidy.new.tab(tag).scan < tidy.new.tab(tag).list.len) {
            r = false;
        }
    }

    if (tidy.new.v32.scan < tidy.new.v32.list.items.len)
        r = false;

    return r;
}

inline fn isPointer(x: u32) bool {
    const tag = x >> 27;
    return tag >= @backingInt(Tag.duo) and tag <= @backingInt(Tag.ext);
}

fn pullV32(tidy: *Tidy) !void {
    const tab = &tidy.new.v32;

    var i = tab.scan;

    while (i < tab.list.items.len) : (i += 1) {
        const x = tab.list.items[i];
        if (!isPointer(x)) continue;
        // Copying a nested vector can relocate the word buffer.
        const new = try tidy.forward(x);
        tab.list.items[i] = new;
    }

    tab.scan = i;
}

fn pull(tidy: *Tidy, comptime tag: Tag) !void {
    const tab = tidy.new.tab(tag);

    var i = tab.scan;
    while (i < tab.list.len) : (i += 1) {
        try tidy.drag(tag, tab, i);
    }

    tab.scan = i;
}

fn drag(tidy: *Tidy, comptime tag: Tag, tab: *Tab(tag), i: Ptr.Idx) !void {
    inline for (comptime std.meta.fieldNames(Col(tag)), 0..) |_, j| {
        const col: Col(tag) = @fromBackingInt(@intCast(j));
        const x = tab.cell(col, i).*;
        if (isPointer(x)) {
            // Copy can grow this same table. Reacquire the cell afterwards.
            const new = try tidy.forward(x);
            tab.cell(col, i).* = new;
        }
    }
}

test "the scan filter matches the pointer tables for every tag prefix" {
    for (0..32) |bits| {
        var expected = false;
        inline for (Wisp.pointerTags) |tag| {
            if (@backingInt(@as(Tag, tag)) == bits) expected = true;
        }
        const first = @as(u32, @intCast(bits)) << 27;
        try std.testing.expectEqual(expected, isPointer(first));
        try std.testing.expectEqual(expected, isPointer(first | 0x07ffffff));
    }
}

test "garbage collection of conses" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);

    defer heap.deinit();

    _ = try heap.cons(1, 2);

    const cons = Row(.duo){
        .car = 3,
        .cdr = 4,
    };

    const cons1 = try heap.new(.duo, cons);

    var tidy = try Tidy.init(&heap);
    const cons2 = try tidy.copy(cons1);
    try tidy.scan();
    heap = tidy.done();

    try std.testing.expectEqual(heap.vat.duo.list.len, 1);
    try std.testing.expectEqual(cons, try heap.row(.duo, cons2));
}

test "collection updates nested vectors when the word buffer grows" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    const child = try heap.filledv32(1024, 42);
    var parent = try heap.newv32(&.{child});
    var roots = [_]*u32{&parent};
    try gc(&heap, &roots);

    const moved = (try heap.v32slice(parent))[0];
    try std.testing.expectEqual(heap.era, Ptr.from(moved).era);
    try std.testing.expectEqual(42, (try heap.v32slice(moved))[1023]);
}

test "garbage collection preserves the pin sequence" {
    var heap = try Heap.init(
        std.testing.allocator,
        std.testing.io,
        .e0,
    );
    defer heap.deinit();

    const first = try heap.newPin(41);
    try gc(&heap, &.{});
    const second = try heap.newPin(42);

    try std.testing.expectEqual(
        @as(u27, 1),
        Wisp.Imm.from(first).idx,
    );
    try std.testing.expectEqual(
        @as(u27, 2),
        Wisp.Imm.from(second).idx,
    );
}

test "read and tidy" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    const t1 = try Sexp.read(&heap, "(foo (bar (baz)))");
    const v1 = try heap.intern("X", heap.base);

    try heap.set(.sym, .val, v1, t1);
    try gc(&heap, &.{});

    try std.testing.expectEqual(Era.e1, heap.era);
    try std.testing.expectEqual(std.testing.io.userdata, heap.cap.userdata);
    try std.testing.expectEqual(std.testing.io.vtable, heap.cap.vtable);

    const v2 = try heap.intern("X", heap.base);
    const t2 = try heap.get(.sym, .val, v2);

    try Sexp.expectDump("(FOO (BAR (BAZ)))", &heap, t2);
}

test "tidy ephemeral strings" {
    var heap = try Heap.init(std.testing.allocator, std.testing.io, .e0);
    defer heap.deinit();

    const x = try Sexp.read(&heap,
        \\ ("foo" "bar" "baz")
    );

    const foo = try heap.get(.duo, .car, x);
    try heap.set(.sym, .val, try heap.intern("X", heap.base), foo);

    const n1 = heap.vat.v08.list.len;
    const bytes = heap.v08.items.len;
    try gc(&heap, &.{});
    const n2 = heap.vat.v08.list.len;

    try std.testing.expectEqual(n1 - 2, n2);
    try std.testing.expectEqual(bytes - "barbaz".len, heap.v08.items.len);
    const live = try heap.get(.sym, .val, try heap.intern("X", heap.base));
    try std.testing.expectEqualStrings("foo", try heap.v08slice(live));
}
