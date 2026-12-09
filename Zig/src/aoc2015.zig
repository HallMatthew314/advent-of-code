const std = @import("std");
const Io = std.Io;
const mem = std.mem;
const Allocator = mem.Allocator;
const ArrayList = std.ArrayList;
const fmt = std.fmt;
const AutoHashMap = std.AutoHashMap;
const Md5 = std.crypto.hash.Md5;

const root = @import("root");
const AppError = root.AppError;
const printStdout = root.printStdout;
const common = @import("common.zig");

pub const day01 = struct {
    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP1(input);
        try printStdout(io, "Answer for 2015-01-1: {d}\n", .{answer});
    }

    pub fn calcP1(input: []const u8) i64 {
        var acc: i64 = 0;

        for (0..input.len) |i| {
            switch (input[i]) {
                '(' => {
                    acc += 1;
                },
                ')' => {
                    acc -= 1;
                },
                else => {},
            }
        }

        return acc;
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP2(input);

        if (answer) |a| {
            try printStdout(io, "Answer for 2015-01-2: {d}\n", .{a});
        } else {
            try printStdout(io, "Answer for 2015-01-2: elevator never enters basement\n", .{});
        }
    }

    pub fn calcP2(input: []const u8) ?usize {
        var floor: i64 = 0;

        for (0..input.len) |i| {
            switch (input[i]) {
                '(' => {
                    floor += 1;
                },
                ')' => {
                    floor -= 1;
                },
                else => {},
            }

            if (floor < 0) return i + 1;
        }

        return null;
    }
};

pub const day02 = struct {
    pub const Present = struct {
        l: u64,
        h: u64,
        w: u64,

        // expects format /^\d+x\d+x\d+$/
        pub fn fromString(string: []const u8) error{WrongInputFormat}!Present {
            //std.debug.print("fromString given '{s}'", .{string});

            const first_x = mem.findScalar(u8, string, 'x') orelse return error.WrongInputFormat;
            const l = if (fmt.parseInt(u64, string[0..first_x], 10)) |i|
                i
            else |_|
                return error.WrongInputFormat;

            //std.debug.print("here\n", .{});
            if (first_x + 1 >= string.len)
                return error.WrongInputFormat;
            const string2 = string[first_x + 1 ..];
            const second_x = mem.findScalar(u8, string2, 'x') orelse
                return error.WrongInputFormat;
            const h = if (fmt.parseInt(u64, string2[0..second_x], 10)) |i|
                i
            else |_|
                return error.WrongInputFormat;

            if (second_x + 1 >= string.len)
                return error.WrongInputFormat;
            const w = if (fmt.parseInt(u64, string2[second_x + 1 ..], 10)) |i|
                i
            else |_|
                return error.WrongInputFormat;

            return .{ .l = l, .h = h, .w = w };
        }

        pub fn requiredPaper(self: Present) u64 {
            const a = self.l * self.h;
            const b = self.l * self.w;
            const c = self.h * self.w;
            const slack = @min(a, b, c);

            return 2 * (a + b + c) + slack;
        }

        pub fn requiredRibbon(self: Present) u64 {
            const vol = self.l * self.h * self.w;

            const a = 2 * (self.l + self.h);
            const b = 2 * (self.l + self.w);
            const c = 2 * (self.h + self.w);
            const perimeter = @min(a, b, c);

            return perimeter + vol;
        }
    };

    fn parseInput(gpa: Allocator, input: []const u8) AppError!ArrayList(Present) {
        var presents = ArrayList(Present).empty;
        errdefer presents.deinit(gpa);

        var items = mem.splitAny(u8, input, &std.ascii.whitespace);
        while (items.next()) |item| {
            if (item.len == 0) continue; // why are iterators like this
            const present = try Present.fromString(item);
            try presents.append(gpa, present);
        }

        return presents;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var presents = try parseInput(gpa, input);
        errdefer presents.deinit(gpa);

        var answer: u64 = 0;
        for (0..presents.items.len) |i| answer += presents.items[i].requiredPaper();

        try printStdout(io, "Answer for 2015-02-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var presents = try parseInput(gpa, input);
        errdefer presents.deinit(gpa);

        var answer: u64 = 0;
        for (0..presents.items.len) |i| answer += presents.items[i].requiredRibbon();

        try printStdout(io, "Answer for 2015-02-2: {d}\n", .{answer});
    }
};

pub const day03 = struct {
    const Point = common.Point(i64);
    const Grid = AutoHashMap(Point, void);

    pub fn calcP1(gpa: Allocator, input: []const u8) error{OutOfMemory}!usize {
        var grid = Grid.init(gpa);
        defer grid.deinit();
        var loc = Point.origin;

        try grid.put(loc, {});

        for (0..input.len) |i| {
            const v = switch (input[i]) {
                '^' => Point{ .x = 0, .y = -1 },
                'v' => Point{ .x = 0, .y = 1 },
                '<' => Point{ .x = -1, .y = 0 },
                '>' => Point{ .x = 1, .y = 0 },
                else => continue,
            };
            loc = loc.add(v);
            try grid.put(loc, {});
        }

        return grid.count();
    }

    pub fn calcP2(gpa: Allocator, input: []const u8) error{OutOfMemory}!usize {
        var grid = Grid.init(gpa);
        defer grid.deinit();

        var santa = Point.origin;
        var robot = Point.origin;

        try grid.put(Point.origin, {});

        var santas_turn = true;

        for (0..input.len) |i| {
            const v = switch (input[i]) {
                '^' => Point{ .x = 0, .y = -1 },
                'v' => Point{ .x = 0, .y = 1 },
                '<' => Point{ .x = -1, .y = 0 },
                '>' => Point{ .x = 1, .y = 0 },
                else => continue,
            };

            if (santas_turn) {
                santa = santa.add(v);
                try grid.put(santa, {});
                santas_turn = false;
            } else {
                robot = robot.add(v);
                try grid.put(robot, {});
                santas_turn = true;
            }
        }

        return grid.count();
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(gpa, input);
        try printStdout(io, "Answer for 2015-03-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input);
        try printStdout(io, "Answer for 2015-03-2: {d}\n", .{answer});
    }
};

pub const day04 = struct {
    pub fn calcP1(key: []const u8) usize {
        return search(key, 5);
    }

    pub fn calcP2(key: []const u8) usize {
        return search(key, 6);
    }

    fn startsWithNZeroes(buf: []const u8, n: usize) bool {
        const half = @divFloor(n, 2);
        const even = @mod(n, 2) == 0;

        if (!mem.containsAtLeastScalar(u8, buf[0..half], 0, half)) return false;

        return even or (buf[half] < 0x10);
    }

    fn search(key: []const u8, n_zeroes: usize) usize {
        var buf: [32]u8 = @splat(0);
        @memcpy(buf[0..key.len], key);
        var n: usize = 1;
        const nul = [_]u8{0};

        std.debug.print("now frying your cpu (mining advent coin)\n", .{});
        std.debug.print("searching for digest starting with '{d} zeroes'\n", .{n_zeroes});

        while (true) {
            if (@mod(n, 50_000) == 0) {
                std.debug.print("info: n={d}\n", .{n});
            }

            if (mem.print(buf[key.len..], "{d}", .{n})) |_| {
                // all good
            } else |_| @panic("n grew too large for the buffer");

            const input = mem.trimEnd(u8, &buf, &nul);
            const digest = Md5.hashResult(input);

            if (startsWithNZeroes(&digest, n_zeroes)) {
                //std.debug.print("found: [{any}]\n", .{digest});
                return n;
            }

            n += 1;
        }
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const key = mem.trim(u8, input, &std.ascii.whitespace);
        const answer = calcP1(key);
        try printStdout(io, "Answer for 2015-04-1: {d}\n", .{answer});
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const key = mem.trim(u8, input, &std.ascii.whitespace);
        const answer = calcP2(key);
        try printStdout(io, "Answer for 2015-04-2: {d}\n", .{answer});
    }
};
