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

pub const day03 = struct {
    const Triplet = @Vector(3, u32);

    fn parseP1(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!ArrayList(Triplet) {
        var trips = ArrayList(Triplet).empty;
        errdefer trips.deinit(gpa);

        var nums = common.splitWhitespace(input);

        while (true) {
            const xs = nums.next() orelse return error.WrongInputFormat;
            const x = try common.parseIntOrWIF(u32, xs, 10);
            const ys = nums.next() orelse return error.WrongInputFormat;
            const y = try common.parseIntOrWIF(u32, ys, 10);
            const zs = nums.next() orelse return error.WrongInputFormat;
            const z = try common.parseIntOrWIF(u32, zs, 10);
            const t = Triplet{ x, y, z };
            try trips.append(gpa, t);

            if (nums.peek() == null) return trips;
        }
    }

    pub fn calcP1(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!usize {
        var total: usize = 0;

        var trips = try parseP1(gpa, input);
        defer trips.deinit(gpa);

        for (trips.items) |trip| {
            const c = @max(trip[0], trip[1], trip[2]);
            const a_plus_b = trip[0] + trip[1] + trip[2] - c;
            if (a_plus_b > c) total += 1;
        }

        return total;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(gpa, input);
        try printStdout(io, "Answer for 2016-03-1: {d}\n", .{answer});
    }

    fn parseP2(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!ArrayList(Triplet) {
        var trips = ArrayList(Triplet).empty;
        errdefer trips.deinit(gpa);

        var nums = common.splitWhitespace(input);

        while (true) {
            var t1: Triplet = undefined;
            var t2: Triplet = undefined;
            var t3: Triplet = undefined;

            const x1s = nums.next() orelse return error.WrongInputFormat;
            t1[0] = try common.parseIntOrWIF(u32, x1s, 10);
            const x2s = nums.next() orelse return error.WrongInputFormat;
            t2[0] = try common.parseIntOrWIF(u32, x2s, 10);
            const x3s = nums.next() orelse return error.WrongInputFormat;
            t3[0] = try common.parseIntOrWIF(u32, x3s, 10);
            const y1s = nums.next() orelse return error.WrongInputFormat;
            t1[1] = try common.parseIntOrWIF(u32, y1s, 10);
            const y2s = nums.next() orelse return error.WrongInputFormat;
            t2[1] = try common.parseIntOrWIF(u32, y2s, 10);
            const y3s = nums.next() orelse return error.WrongInputFormat;
            t3[1] = try common.parseIntOrWIF(u32, y3s, 10);
            const z1s = nums.next() orelse return error.WrongInputFormat;
            t1[2] = try common.parseIntOrWIF(u32, z1s, 10);
            const z2s = nums.next() orelse return error.WrongInputFormat;
            t2[2] = try common.parseIntOrWIF(u32, z2s, 10);
            const z3s = nums.next() orelse return error.WrongInputFormat;
            t3[2] = try common.parseIntOrWIF(u32, z3s, 10);

            try trips.append(gpa, t1);
            try trips.append(gpa, t2);
            try trips.append(gpa, t3);

            if (nums.peek() == null) return trips;
        }
    }

    pub fn calcP2(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!usize {
        var total: usize = 0;

        var trips = try parseP2(gpa, input);
        defer trips.deinit(gpa);

        for (trips.items) |trip| {
            const c = @max(trip[0], trip[1], trip[2]);
            const a_plus_b = trip[0] + trip[1] + trip[2] - c;
            if (a_plus_b > c) total += 1;
        }

        return total;
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input);
        try printStdout(io, "Answer for 2016-03-2: {d}\n", .{answer});
    }
};

pub const day04 = struct {
    const Count = struct {
        letter: u8,
        n: usize,
    };

    // we want the opposite sorting direction
    fn greaterThanCount(_: void, lhs: Count, rhs: Count) bool {
        if (lhs.n == rhs.n) {
            return lhs.letter < rhs.letter;
        } else {
            return lhs.n > rhs.n;
        }
    }

    fn validateRoom(
        gpa: Allocator,
        room: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!?usize {
        const name_end = mem.findScalarLast(u8, room, '-') orelse
            return error.WrongInputFormat;
        const name = room[0..name_end];
        const chk_start = mem.findScalarLast(u8, room, '[') orelse
            return error.WrongInputFormat;
        const chk = room[chk_start + 1 .. room.len - 1];

        var tally = common.Tally(u8).init(gpa);
        defer tally.deinit();

        for (name) |c| {
            if (c != '-') try tally.increment(c);
        }

        var counts = try gpa.alloc(Count, tally.map.count());
        defer gpa.free(counts);

        var it = tally.map.iterator();
        var i: usize = 0;
        while (it.next()) |e| {
            counts[i] = .{ .letter = e.key_ptr.*, .n = e.value_ptr.* };
            i += 1;
        }

        mem.sort(Count, counts, {}, greaterThanCount);

        //std.debug.print("expected sum:{s}, actual: {any}\n", .{ chk, counts[0..5] });
        for (0..chk.len) |c| {
            if (chk[c] != counts[c].letter) {
                //std.debug.print("{c} should have been {c}\n", .{counts[c].letter, chk[c]});
                return null;
            }
        }

        const id_s = room[name_end + 1 .. chk_start];
        const id = try common.parseIntOrWIF(usize, id_s, 10);
        return id;
    }

    pub fn calcP1(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!usize {
        var total: usize = 0;

        var lines = common.splitWhitespace(input);
        while (lines.next()) |line| {
            const id = try validateRoom(gpa, line);
            if (id) |i| total += i;
        }

        return total;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(gpa, input);
        try printStdout(io, "Answer for 2016-04-1: {d}\n", .{answer});
    }

    fn decryptChar(c: u8, key: u8) u8 {
        if (c == '-') return ' ';

        return @mod(((c - 'a') + key), 26) + 'a';
    }

    fn decryptRoom(
        gpa: Allocator,
        ciphertext: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }![]u8 {
        const id_end = mem.findScalarLast(u8, ciphertext, '[') orelse
            return error.WrongInputFormat;
        const text_end = mem.findScalarLast(u8, ciphertext, '-') orelse
            return error.WrongInputFormat;

        const id = try common.parseIntOrWIF(u64, ciphertext[text_end + 1 .. id_end], 10);
        const key: u8 = @intCast(@mod(id, 26));

        const plaintext = try gpa.alloc(u8, text_end);
        errdefer gpa.free(plaintext);

        for (0..text_end) |i| {
            plaintext[i] = decryptChar(ciphertext[i], key);
        }

        return plaintext;
    }

    pub fn calcP2(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!usize {
        const target = "northpole object storage";
        var lines = common.splitWhitespace(input);
        while (lines.next()) |line| {
            if (try validateRoom(gpa, line)) |id| {
                const decrypted = try decryptRoom(gpa, line);
                defer gpa.free(decrypted);
                if (mem.eql(u8, decrypted, target)) return id;
                //std.debug.print("{s} => '{s}'\n", .{ line, decrypted });
            }
        }

        return error.WrongInputFormat;
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input);
        try printStdout(io, "Answer for 2016-04-2: {d}\n", .{answer});
    }
};

pub const day06 = struct {
    const Tally = common.Tally(u8);
    const Cmp = *const fn (usize, usize) bool;

    fn lt(x: usize, y: usize) bool {
        return x < y;
    }

    fn gt(x: usize, y: usize) bool {
        return x > y;
    }

    fn findMinLetter(t: Tally) u8 {
        return findLetter(t, lt, std.math.maxInt(usize));
    }

    fn findMaxLetter(t: Tally) u8 {
        return findLetter(t, gt, 0);
    }

    fn findLetter(t: Tally, comptime cmp: Cmp, comptime n: usize) u8 {
        var letter: u8 = 0;
        var letter_count: usize = n;

        var it = t.map.iterator();
        while (it.next()) |e| {
            if (cmp(e.value_ptr.*, letter_count)) {
                letter = e.key_ptr.*;
                letter_count = e.value_ptr.*;
            }
        }

        return letter;
    }

    fn decrypt(
        gpa: Allocator,
        input: []const u8,
        comptime exp_word_len: usize,
        find_letter: *const fn (Tally) u8,
    ) error{ OutOfMemory, WrongInputFormat }![exp_word_len]u8 {
        var tallies: [exp_word_len]Tally = undefined;
        for (0..tallies.len) |i| tallies[i] = Tally.init(gpa);
        defer for (&tallies) |*t| t.deinit();

        var words = common.splitWhitespace(input);
        while (words.next()) |word| {
            if (word.len != exp_word_len) return error.WrongInputFormat;

            for (0..word.len) |i| {
                try tallies[i].increment(word[i]);
            }
        }

        var final: [exp_word_len]u8 = undefined;
        for (0..final.len) |i| {
            const c = find_letter(tallies[i]);
            final[i] = c;
        }

        return final;
    }

    pub fn calcP1(
        gpa: Allocator,
        input: []const u8,
        comptime exp_word_len: usize,
    ) error{ OutOfMemory, WrongInputFormat }![exp_word_len]u8 {
        return decrypt(gpa, input, exp_word_len, findMaxLetter);
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(gpa, input, 8);
        try printStdout(io, "Answer for 2016-06-1: {s}\n", .{answer});
    }

    pub fn calcP2(
        gpa: Allocator,
        input: []const u8,
        comptime exp_word_len: usize,
    ) error{ OutOfMemory, WrongInputFormat }![exp_word_len]u8 {
        return decrypt(gpa, input, exp_word_len, findMinLetter);
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input, 8);
        try printStdout(io, "Answer for 2016-06-2: {s}\n", .{answer});
    }
};
