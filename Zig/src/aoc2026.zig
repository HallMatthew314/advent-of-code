const std = @import("std");
const Io = std.Io;
const mem = std.mem;
const Allocator = mem.Allocator;
const ArrayList = std.ArrayList;
const AutoHashMap = std.hash_map.AutoHashMap;
const fmt = std.fmt;

const root = @import("root");
const AppError = root.AppError;
const printStdout = root.printStdout;

pub const day01 = struct {
    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var ids = try tallyIds(gpa, input);
        defer ids.deinit();

        const answer = calcP1(ids);
        try printStdout(io, "Answer for 2026-01-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var ids = try tallyIds(gpa, input);
        defer ids.deinit();

        const answer = calcP2(ids);
        try printStdout(io, "Answer for 2026-01-2: {d}\n", .{answer});
    }

    fn calcAnswer(ids: AutoHashMap(i64, i64), comptime start_n: i64, f: *const fn (i64, i64) bool) i64 {
        var entries = ids.iterator();

        var id1: i64 = 0;
        var id1n: i64 = start_n;
        var id2: i64 = 0;
        var id2n: i64 = start_n;
        var id3: i64 = 0;
        var id3n: i64 = start_n;

        while (entries.next()) |e| {
            if (f(id3n, e.value_ptr.*)) {
                id3n = e.value_ptr.*;
                id3 = e.key_ptr.*;

                if (f(id2n, id3n)) {
                    mem.swap(i64, &id2, &id3);
                    mem.swap(i64, &id2n, &id3n);

                    if (f(id1n, id2n)) {
                        mem.swap(i64, &id1, &id2);
                        mem.swap(i64, &id1n, &id2n);
                    }
                }
            }
        }

        return id1 * id2 * id3;
    }

    fn tallyIds(gpa: Allocator, text: []const u8) error{ OutOfMemory, WrongInputFormat }!std.AutoHashMap(i64, i64) {
        var ids: std.AutoHashMap(i64, i64) = .init(gpa);
        errdefer ids.deinit();

        var it = mem.splitAny(u8, text, &std.ascii.whitespace);
        while (it.next()) |slice| {
            //std.debug.print("now trying to parse [{s}]", .{slice});
            if (slice.len == 0) continue;
            const id = if (fmt.parseInt(i64, slice, 10)) |i|
                i
            else |_| // ParseIntError
                return error.WrongInputFormat;

            if (ids.get(id)) |count| {
                try ids.put(id, count + 1);
            } else {
                try ids.put(id, 1);
            }
        }

        return ids;
    }

    fn lt(x: i64, y: i64) bool {
        return x < y;
    }

    fn gt(x: i64, y: i64) bool {
        return x > y;
    }

    pub fn calcP1(ids: AutoHashMap(i64, i64)) i64 {
        return calcAnswer(ids, 0, lt);
    }

    pub fn calcP2(ids: AutoHashMap(i64, i64)) i64 {
        return calcAnswer(ids, std.math.maxInt(i64), gt);
    }
};

pub const day02 = struct {
    fn validateInput(input: []const u8) error{WrongInputFormat}!void {
        for (0..input.len) |i| {
            if (mem.findScalar(u8, "roygbv", input[i]) == null) {
                std.debug.print("2026-02 input validator got bad char: '{c}'", .{input[i]});
                return error.WrongInputFormat;
            }
        }
    }

    // assumes valid letter
    fn letterToInt(letter: u8) i8 {
        //std.debug.print("letterToInt got '{d}'\n", .{letter});
        return switch (letter) {
            'r' => 0,
            'o' => 1,
            'y' => 2,
            'g' => 3,
            'b' => 4,
            'v' => 5,
            else => unreachable,
        };
    }

    fn intToLetter(i: i8) u8 {
        return switch (i) {
            0 => 'r',
            1 => 'o',
            2 => 'y',
            3 => 'g',
            4 => 'b',
            5 => 'v',
            else => unreachable,
        };
    }

    // assumes valid input
    pub fn calcP1(input: []const u8) u64 {
        var current: u8 = 'r';
        var steps: u64 = 0;

        for (0..input.len) |i| {
            const inst = input[i];

            // screw it
            if (mem.findScalar(u8, "roygbv", inst) == null) continue;

            if (current == inst) {
                steps += 6;
            } else {
                // y = z - x mod 6
                const x = letterToInt(current);
                const z = letterToInt(inst);
                const y = @mod(z - x, 6);
                steps += @intCast(y);
                current = inst;
            }
        }

        return steps;
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        try validateInput(trimmed);
        const answer = calcP1(trimmed);
        try printStdout(io, "Answer for 2026-02-1: {d}\n", .{answer});
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        try validateInput(trimmed);
        const answer = calcP2(trimmed);
        try printStdout(io, "Answer for 2026-02-2: {d}\n", .{answer});
    }

    // probably a nicer way, i don't care
    pub fn calcP2(input: []const u8) u64 {
        var steps = [6]u64{ 0, 0, 0, 0, 0, 0 };
        for (0..input.len) |i| {
            switch (input[i]) {
                'r' => {
                    steps[0] += 1;
                },
                'o' => {
                    steps[5] += 1;
                },
                'y' => {
                    steps[4] += 1;
                },
                'g' => {
                    steps[3] += 1;
                },
                'b' => {
                    steps[2] += 1;
                },
                'v' => {
                    steps[1] += 1;
                },
                else => unreachable,
            }
        }

        var total = steps[0] * 6;
        var gap: u64 = 5;
        for (1..steps.len) |i| {
            if (steps[i] > 0) {
                total += gap;
                total += 6 * (steps[i] - 1);
                gap = 5;
            } else {
                gap -= 1;
            }
        }

        return total;
    }
};
