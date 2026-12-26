const std = @import("std");
const Io = std.Io;
const mem = std.mem;
const Allocator = mem.Allocator;
const ArrayList = std.ArrayList;
const fmt = std.fmt;
const AutoHashMap = std.AutoHashMap;
const Md5 = std.crypto.hash.Md5;
const StringHashMap = std.hash_map.StringHashMap;

const root = @import("root");
const AppError = root.AppError;
const printStdout = root.printStdout;
const common = @import("common.zig");

pub const day01 = struct {
    const V = common.Point(i64);
    const directions = [_]V{
        V{ .x = 0, .y = 1 }, // north
        V{ .x = 1, .y = 0 }, // east
        V{ .x = 0, .y = -1 }, // south
        V{ .x = -1, .y = 0 }, // west
    };

    pub fn calcP1(input: []const u8) error{WrongInputFormat}!u64 {
        var loc = V{ .x = 0, .y = 0 };
        var di: usize = 0;

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var steps = mem.splitSequence(u8, trimmed, ", ");
        while (steps.next()) |step| {
            if (step.len == 0) continue;

            if (step[0] == 'R') {
                // turn right
                di = @mod(di + 1, 4);
            } else if (step[0] == 'L') {
                // turn left
                di = if (di == 0) 3 else di - 1;
            } else {
                return error.WrongInputFormat;
            }

            const dist = try common.parseIntOrWIF(i64, step[1..], 10);
            const move = directions[di].multScalar(dist);
            loc = loc.add(move);
        }

        return @abs(loc.x) + @abs(loc.y);
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(input);
        try printStdout(io, "Answer for 2016-01-1: {d}\n", .{answer});
    }

    pub fn calcP2(gpa: Allocator, input: []const u8) error{ OutOfMemory, WrongInputFormat }!u64 {
        var loc = V{ .x = 0, .y = 0 };
        var di: usize = 0;

        var seen = AutoHashMap(V, void).init(gpa);
        defer seen.deinit();
        try seen.put(loc, {});

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var steps = mem.splitSequence(u8, trimmed, ", ");
        while (steps.next()) |step| {
            if (step.len == 0) continue;

            if (step[0] == 'R') {
                // turn right
                di = @mod(di + 1, 4);
            } else if (step[0] == 'L') {
                // turn left
                di = if (di == 0) 3 else di - 1;
            } else {
                return error.WrongInputFormat;
            }

            const dist = try common.parseIntOrWIF(usize, step[1..], 10);

            for (0..dist) |_| {
                loc = loc.add(directions[di]);

                if (seen.contains(loc)) {
                    return @abs(loc.x) + @abs(loc.y);
                } else {
                    try seen.put(loc, {});
                }
            }
        }

        // no locations visited twice
        return error.WrongInputFormat;
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input);
        try printStdout(io, "Answer for 2016-01-2: {d}\n", .{answer});
    }
};

pub const day02 = struct {
    const Cursor = common.Point(i64);

    pub fn calcP1(input: []const u8) error{WrongInputFormat}!u64 {
        var cursor = Cursor.origin;
        var acc: u64 = 0;

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, "\r\n");
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            for (line) |c| {
                switch (c) {
                    'U' => {
                        if (cursor.y > -1)
                            cursor = cursor.bumpY(-1);
                    },
                    'D' => {
                        if (cursor.y < 1)
                            cursor = cursor.bumpY(1);
                    },
                    'L' => {
                        if (cursor.x > -1)
                            cursor = cursor.bumpX(-1);
                    },
                    'R' => {
                        if (cursor.x < 1)
                            cursor = cursor.bumpX(1);
                    },
                    else => {
                        return error.WrongInputFormat;
                    },
                }
            }
            acc *= 10;
            var d: i64 = switch (cursor.y) {
                -1 => 2,
                0 => 5,
                1 => 8,
                else => unreachable,
            };
            d += cursor.x;
            acc += @intCast(d);
        }
        return acc;
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(input);
        try printStdout(io, "Answer for 2016-02-1: {d}\n", .{answer});
    }

    pub fn calcP2(input: []const u8) error{WrongInputFormat}!u64 {
        var cursor = Cursor{ .x = -2, .y = 0 };
        var acc: u64 = 0;

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, "\r\n");
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            for (line) |c| {
                const new_cur = switch (c) {
                    'U' => cursor.bumpY(-1),
                    'D' => cursor.bumpY(1),
                    'L' => cursor.bumpX(-1),
                    'R' => cursor.bumpX(1),
                    else => {
                        return error.WrongInputFormat;
                    },
                };

                if (@abs(new_cur.x) + @abs(new_cur.y) <= 2)
                    cursor = new_cur;
            }

            acc *= 0x10;
            var d: i64 = switch (cursor.y) {
                (-2) => 0x1,
                (-1) => 0x3,
                0 => 0x7,
                1 => 0xB,
                2 => 0xD,
                else => unreachable,
            };
            d += cursor.x;
            acc += @intCast(d);
        }

        return acc;
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(input);
        try printStdout(io, "Answer for 2016-02-2: {X}\n", .{answer});
    }
};
