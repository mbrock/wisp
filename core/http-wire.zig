//! Incremental HTTP/1 framing. Never wait for a byte and never consume the
//! beginning of the next request while finishing this one.
const std = @import("std");
const Host = @import("host.zig");
const http = std.http;
const Allocator = std.mem.Allocator;

pub const Input = struct {
    bytes: [Host.max_head]u8 = undefined,
    used: usize = 0,
    scanned: usize = 0,
    parser: http.HeadParser = .{},

    fn consume(in: *Input, n: usize) void {
        if (n == 0) return;
        std.mem.copyForwards(u8, &in.bytes, in.bytes[n..in.used]);
        in.used -= n;
        in.scanned = 0;
    }

    pub fn head(in: *Input, a: Allocator) !?Head {
        in.scanned += in.parser.feed(in.bytes[in.scanned..in.used]);
        if (in.parser.state != .finished) {
            if (in.used == in.bytes.len) return error.TooManyHeaders;
            return null;
        }
        // The request may outlive the connection. Copy the entire head once
        // and borrow all field values from that copy through the first turn.
        const raw = try a.dupe(u8, in.bytes[0..in.scanned]);
        const result = try parse(a, raw);
        in.consume(in.scanned);
        in.parser = .{};
        return result;
    }
};

pub const Head = struct {
    request: Host.Request,
    version: http.Version,
    keep: bool,
    expect: bool,
    chunked: bool,
    length: usize,
};

fn parse(a: Allocator, raw: []const u8) !Head {
    const head = try http.Server.Request.Head.parse(raw);
    if (!std.mem.startsWith(u8, head.target, "/") or head.method == .CONNECT) return error.BadTarget;
    for (head.target) |c| if (c <= ' ' or c >= 127 or c == '#' or c == '\\') return error.BadTarget;
    if (head.transfer_compression != .identity or (head.content_length != null and head.transfer_encoding != .none)) return error.BadFraming;
    if (!head.method.requestHasBody() and ((head.content_length orelse 0) != 0 or head.transfer_encoding != .none or head.expect != null)) return error.BadFraming;
    if ((head.content_length orelse 0) > Host.max_body) return error.StreamTooLong;

    var keep = head.keep_alive;
    var headers: std.ArrayList(http.Header) = .empty;
    var has_host = false;
    var lines = std.mem.splitSequence(u8, raw, "\r\n");
    _ = lines.first();
    while (lines.next()) |line| {
        if (line.len == 0) break;
        if (headers.items.len >= Host.max_headers) return error.TooManyHeaders;
        const colon = std.mem.findScalar(u8, line, ':') orelse return error.BadHeader;
        const name = line[0..colon];
        const value = std.mem.trim(u8, line[colon + 1 ..], " \t");
        const header = http.Header{ .name = name, .value = value };
        if (!Host.validHeader(header)) return error.BadHeader;
        if (std.ascii.eqlIgnoreCase(name, "host")) {
            if (has_host or value.len == 0) return error.BadHeader;
            has_host = true;
        } else if (std.ascii.eqlIgnoreCase(name, "content-length")) {
            for (value) |c| if (!std.ascii.isDigit(c)) return error.BadFraming;
        } else if (std.ascii.eqlIgnoreCase(name, "transfer-encoding")) {
            if (!std.ascii.eqlIgnoreCase(value, "chunked")) return error.BadFraming;
        } else if (std.ascii.eqlIgnoreCase(name, "connection")) {
            if (!std.ascii.eqlIgnoreCase(value, "keep-alive")) keep = false;
        } else if (std.ascii.eqlIgnoreCase(name, "expect")) {
            if (!std.ascii.eqlIgnoreCase(value, "100-continue")) return error.HttpExpectationFailed;
        }
        try headers.append(a, header);
    }
    if (!has_host and head.version == .@"HTTP/1.1") return error.BadHeader;
    var parts = std.mem.splitScalar(u8, head.target, '?');
    const path = parts.first();
    return .{
        .request = .{ .method = @tagName(head.method), .path = path, .query = parts.rest(), .headers = headers.items, .deadline = undefined },
        .version = head.version,
        .keep = keep,
        .expect = head.expect != null,
        .chunked = head.transfer_encoding == .chunked,
        .length = @intCast(head.content_length orelse 0),
    };
}

pub const Body = struct {
    state: enum { fixed, size, data, suffix, trailers },
    bytes: []u8,
    used: usize = 0,
    remaining: usize = 0,
    scanned: usize = 0,
    trailer_bytes: usize = 0,

    pub fn init(a: Allocator, head: Head) !Body {
        return .{
            .state = if (head.chunked) .size else .fixed,
            .bytes = try a.alloc(u8, if (head.chunked) Host.max_body else head.length),
            .remaining = head.length,
        };
    }

    pub fn take(body: *Body, in: *Input) !?[]const u8 {
        var pos: usize = 0;
        defer in.consume(pos);
        while (true) switch (body.state) {
            .fixed, .data => {
                const n = @min(body.remaining, in.used - pos);
                @memcpy(body.bytes[body.used..][0..n], in.bytes[pos..][0..n]);
                body.used += n;
                body.remaining -= n;
                pos += n;
                if (body.remaining != 0) return null;
                if (body.state == .fixed) return body.bytes[0..body.used];
                body.state = .suffix;
            },
            .suffix, .size, .trailers => {
                const end = std.mem.findScalarPos(u8, in.bytes[0..in.used], pos + body.scanned, '\n') orelse {
                    body.scanned = in.used - pos;
                    if (body.scanned == in.bytes.len) return error.BadFraming;
                    return null;
                };
                body.scanned = 0;
                if (end == pos or in.bytes[end - 1] != '\r') return error.BadFraming;
                const line = in.bytes[pos .. end - 1];
                pos = end + 1;
                switch (body.state) {
                    .suffix => {
                        if (line.len != 0) return error.BadFraming;
                        body.state = .size;
                    },
                    .size => {
                        const digits = std.mem.trimEnd(u8, line[0 .. std.mem.findScalar(u8, line, ';') orelse line.len], " \t");
                        if (digits.len == 0) return error.BadFraming;
                        for (digits) |c| if (!std.ascii.isHex(c)) return error.BadFraming;
                        const len = std.fmt.parseInt(usize, digits, 16) catch return error.StreamTooLong;
                        if (len > body.bytes.len - body.used) return error.StreamTooLong;
                        body.remaining = len;
                        body.state = if (len == 0) .trailers else .data;
                    },
                    .trailers => {
                        if (line.len == 0) return body.bytes[0..body.used];
                        body.trailer_bytes += line.len + 2;
                        if (body.trailer_bytes > Host.max_head) return error.TooManyHeaders;
                        const colon = std.mem.findScalar(u8, line, ':') orelse return error.BadHeader;
                        if (!Host.validHeader(.{ .name = line[0..colon], .value = line[colon + 1 ..] })) return error.BadHeader;
                    },
                    else => unreachable,
                }
            },
        };
    }
};

pub const Output = struct {
    head: []const u8,
    body: []const u8 = "",

    pub fn response(buf: []u8, version: http.Version, keep: bool, is_head: bool, reply: Host.Response) Output {
        var out = std.Io.Writer.fixed(buf);
        const status = reply.status;
        out.print("{s} {d} {s}\r\n", .{ @tagName(version), @backingInt(status), status.phrase() orelse "" }) catch unreachable;
        if (!keep) {
            out.writeAll("connection: close\r\n") catch unreachable;
        } else if (version == .@"HTTP/1.0") out.writeAll("connection: keep-alive\r\n") catch unreachable;
        if (status != .no_content and status != .not_modified)
            out.print("content-length: {d}\r\n", .{reply.body.len}) catch unreachable;
        for (reply.headers) |h| out.print("{s}: {s}\r\n", .{ h.name, h.value }) catch unreachable;
        out.writeAll("\r\n") catch unreachable;
        return .{ .head = out.buffered(), .body = if (is_head) "" else reply.body };
    }
};
