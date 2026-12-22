//! Level-triggered readiness. A watch has a stable address until close;
//! only the event loop closes descriptors, between batches of events.
const std = @import("std");
const posix = std.posix;
const linux = std.os.linux;
const use_epoll = @import("builtin").os.tag == .linux;

pub fn Poller(comptime capacity: usize) type {
    return struct {
        const Self = @This();
        pub const Watch = struct {
            fd: posix.fd_t,
            events: i16 = -1,
            revents: i16 = 0,
        };

        epfd: posix.fd_t = -1,
        fds: [capacity]posix.pollfd = undefined,
        watches: [capacity]*Watch = undefined,
        count: usize = 0,

        pub fn init() !Self {
            if (!use_epoll) return .{};
            const fd = linux.epoll_create1(linux.EPOLL.CLOEXEC);
            switch (linux.errno(fd)) {
                .SUCCESS => return .{ .epfd = @intCast(fd) },
                .NOSYS, .PERM, .ACCES => return .{},
                else => |err| return posix.unexpectedErrno(err),
            }
        }

        pub fn deinit(self: *Self) void {
            if (self.epfd >= 0) _ = posix.system.close(self.epfd);
        }

        pub fn watch(self: *Self, w: *Watch, events: i16) !void {
            if (use_epoll and self.epfd >= 0) {
                w.revents = 0;
                if (w.events == events) return;
                const op: u32 = if (w.events == -1) linux.EPOLL.CTL_ADD else linux.EPOLL.CTL_MOD;
                var ev = linux.epoll_event{ .events = @intCast(events), .data = .{ .ptr = @intFromPtr(w) } };
                switch (linux.errno(linux.epoll_ctl(self.epfd, op, w.fd, &ev))) {
                    .SUCCESS => w.events = events,
                    else => |err| return posix.unexpectedErrno(err),
                }
            } else {
                self.fds[self.count] = .{ .fd = w.fd, .events = events, .revents = 0 };
                self.watches[self.count] = w;
                self.count += 1;
            }
        }

        pub fn wait(self: *Self, timeout: i32) !void {
            if (use_epoll and self.epfd >= 0) {
                var batch: [128]linux.epoll_event = undefined;
                const n = linux.epoll_wait(self.epfd, &batch, batch.len, timeout);
                switch (linux.errno(n)) {
                    .SUCCESS => {},
                    .INTR => return,
                    else => |err| return posix.unexpectedErrno(err),
                }
                for (batch[0..n]) |ev| {
                    const w: *Watch = @ptrFromInt(ev.data.ptr);
                    w.revents = @intCast(ev.events);
                }
            } else {
                _ = try posix.poll(self.fds[0..self.count], timeout);
                for (self.fds[0..self.count], self.watches[0..self.count]) |fd, w| w.revents = fd.revents;
                self.count = 0;
            }
        }
    };
}
