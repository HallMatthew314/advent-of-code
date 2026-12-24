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

pub const day05 = struct {
    const naughty_strings = [_][]const u8{
        "ab", "cd", "pq", "xy",
    };

    fn isVowel(c: u8) bool {
        return switch (c) {
            'a', 'e', 'i', 'o', 'u' => true,
            else => false,
        };
    }

    fn isNaughtyP1(input: []const u8) bool {
        for (naughty_strings) |ns| {
            if (mem.find(u8, input, ns) != null) return true;
        }

        return false;
    }

    fn isNiceP1(input: []const u8) bool {
        if (input.len == 0) return false; // contingency

        if (isNaughtyP1(input)) return false;

        var vowels: usize = 0;
        var found_double = false;

        for (0..input.len - 1) |i| {
            if (isVowel(input[i])) vowels += 1;
            if (input[i] == input[i + 1]) found_double = true;

            if (found_double and vowels >= 3) return true;
        }

        if (isVowel(input[input.len - 1])) vowels += 1;

        return found_double and vowels >= 3;
    }

    pub fn calcP1(input: []const u8) usize {
        var nice: usize = 0;

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, &std.ascii.whitespace);
        while (lines.next()) |line| {
            if (isNiceP1(line)) nice += 1;
        }

        return nice;
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP1(input);
        try printStdout(io, "Answer for 2015-05-1: {d}\n", .{answer});
    }

    fn hasRepeatedPair(input: []const u8) bool {
        for (0..input.len - 3) |i| {
            const pair = input[i .. i + 2];
            const rest = input[i + 2 ..];
            if (mem.find(u8, rest, pair) != null) return true;
        }
        return false;
    }

    fn hasXYX(input: []const u8) bool {
        for (0..input.len - 2) |i| {
            if (input[i] != input[i + 1] and input[i] == input[i + 2])
                return true;
        }
        return false;
    }

    fn isNiceP2(input: []const u8) bool {
        return hasXYX(input) and hasRepeatedPair(input);
    }

    pub fn calcP2(input: []const u8) usize {
        var nice: usize = 0;

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, &std.ascii.whitespace);
        while (lines.next()) |line| {
            if (isNiceP2(line)) nice += 1;
        }

        return nice;
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP2(input);
        try printStdout(io, "Answer for 2015-05-2: {d}\n", .{answer});
    }
};

pub const day06 = struct {
    const Point = common.Point(usize);

    const InstructionType = enum {
        off,
        on,
        toggle,
    };

    const Instruction = struct { InstructionType, Point, Point };

    fn parseInstruction(input: []const u8) error{WrongInputFormat}!Instruction {
        var chunks = mem.splitAny(u8, input, &std.ascii.whitespace);

        const toggleOrTurn = chunks.next() orelse return error.WrongInputFormat;
        var i_type: InstructionType = undefined;

        if (mem.eql(u8, toggleOrTurn, "toggle")) {
            i_type = .toggle;
        } else if (mem.eql(u8, toggleOrTurn, "turn")) {
            const onOrOff = chunks.next() orelse return error.WrongInputFormat;

            if (mem.eql(u8, onOrOff, "on")) {
                i_type = .on;
            } else if (mem.eql(u8, onOrOff, "off")) {
                i_type = .off;
            } else {
                return error.WrongInputFormat;
            }
        } else {
            return error.WrongInputFormat;
        }

        const p1_s = chunks.next() orelse return error.WrongInputFormat;
        const p1 = try Point.fromString(p1_s);

        // through
        _ = chunks.next() orelse return error.WrongInputFormat;

        const p2_s = chunks.next() orelse return error.WrongInputFormat;
        const p2 = try Point.fromString(p2_s);

        return .{ i_type, p1, p2 };
    }

    pub fn parseInput(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!ArrayList(Instruction) {
        var ins = ArrayList(Instruction).empty;
        errdefer ins.deinit(gpa);

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, "\r\n");
        while (lines.next()) |line| {
            const i = try parseInstruction(line);
            try ins.append(gpa, i);
        }

        return ins;
    }

    // assumes p1.x < p2.x and p1.y < p2.y
    pub fn calcP1(instructions: []const Instruction) usize {
        const grid_size = 1_000; // 0-999
        var grid: [grid_size][grid_size]bool = @splat(@splat(false));

        for (instructions) |ins| {
            const do, const p1, const p2 = ins;

            for (p1.y..p2.y + 1) |r| {
                for (p1.x..p2.x + 1) |c| {
                    switch (do) {
                        .toggle => {
                            grid[r][c] = !grid[r][c];
                        },
                        .on => {
                            grid[r][c] = true;
                        },
                        .off => {
                            grid[r][c] = false;
                        },
                    }
                }
            }
        }

        var count_on: usize = 0;
        for (0..grid.len) |r| {
            for (0..grid[r].len) |c| {
                if (grid[r][c]) count_on += 1;
            }
        }

        return count_on;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var ins = try parseInput(gpa, input);
        defer ins.deinit(gpa);

        const answer = calcP1(ins.items);
        try printStdout(io, "Answer for 2015-06-1: {d}\n", .{answer});
    }

    pub fn calcP2(instructions: []const Instruction) u64 {
        const grid_size = 1_000; // 0-999
        var grid: [grid_size][grid_size]u64 = @splat(@splat(0));

        for (instructions) |ins| {
            const do, const p1, const p2 = ins;

            for (p1.y..p2.y + 1) |r| {
                for (p1.x..p2.x + 1) |c| {
                    switch (do) {
                        .toggle => {
                            grid[r][c] += 2;
                        },
                        .on => {
                            grid[r][c] += 1;
                        },
                        .off => {
                            if (grid[r][c] > 0)
                                grid[r][c] -= 1;
                        },
                    }
                }
            }
        }

        var brightness: u64 = 0;
        for (0..grid.len) |r| {
            for (0..grid[r].len) |c| {
                brightness += grid[r][c];
            }
        }

        return brightness;
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var ins = try parseInput(gpa, input);
        defer ins.deinit(gpa);

        const answer = calcP2(ins.items);
        try printStdout(io, "Answer for 2015-06-2: {d}\n", .{answer});
    }
};

pub const day07 = struct {
    const IntOrWireTag = enum {
        int,
        wire,
    };
    const IntOrWire = union(IntOrWireTag) {
        int: u16,
        wire: []const u8,

        fn fromString(input: []const u8) IntOrWire {
            return if (fmt.parseInt(u16, input, 10)) |n|
                IntOrWire{ .int = n }
            else |_|
                IntOrWire{ .wire = input };
        }
    };

    const SignalType = enum {
        direct,
        not,
        lshift,
        rshift,
        andd,
        orr,
    };

    const Signal = union(SignalType) {
        direct: IntOrWire,
        not: IntOrWire,
        lshift: struct { IntOrWire, u16 },
        rshift: struct { IntOrWire, u16 },
        andd: struct { IntOrWire, IntOrWire },
        orr: struct { IntOrWire, IntOrWire },

        fn literal(i: u16) Signal {
            return Signal{ .direct = .{ .int = i } };
        }

        // e.g.
        // 123 -> a
        // NOT x -> b
        // y AND z -> c
        fn parseSignalAndReceiver(
            input: []const u8,
        ) error{WrongInputFormat}!struct {
            Signal,
            []const u8,
        } {
            //std.debug.print("trying to parse: '{s}'\n", .{input});
            var sig: Signal = undefined;
            var chunks = mem.splitAny(u8, input, &std.ascii.whitespace);

            const c1 = chunks.next() orelse return error.WrongInputFormat;
            const c2 = chunks.next() orelse return error.WrongInputFormat;
            if (mem.eql(u8, c1, "NOT")) {
                sig = Signal{ .not = IntOrWire.fromString(c2) };
                // arrow
                _ = chunks.next() orelse return error.WrongInputFormat;
            } else if (mem.eql(u8, c2, "->")) {
                sig = Signal{ .direct = IntOrWire.fromString(c1) };
            } else {
                const c3 = chunks.next() orelse return error.WrongInputFormat;

                const left = IntOrWire.fromString(c1);
                const right = IntOrWire.fromString(c3);

                if (mem.eql(u8, c2, "LSHIFT")) {
                    switch (right) {
                        .int => |i| {
                            sig = Signal{ .lshift = .{ left, i } };
                        },
                        .wire => {
                            return error.WrongInputFormat;
                        },
                    }
                } else if (mem.eql(u8, c2, "RSHIFT")) {
                    switch (right) {
                        .int => |i| {
                            sig = Signal{ .rshift = .{ left, i } };
                        },
                        .wire => {
                            return error.WrongInputFormat;
                        },
                    }
                } else if (mem.eql(u8, c2, "AND")) {
                    sig = Signal{ .andd = .{ left, right } };
                } else if (mem.eql(u8, c2, "OR")) {
                    sig = Signal{ .orr = .{ left, right } };
                } else {
                    return error.WrongInputFormat;
                }
                // arrow
                _ = chunks.next() orelse return error.WrongInputFormat;
            }

            const receiver = chunks.next() orelse return error.WrongInputFormat;
            return .{ sig, receiver };
        }
    };

    const Circuit = StringHashMap(Signal);

    pub fn parseInput(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!Circuit {
        var circuit = Circuit.init(gpa);
        errdefer circuit.deinit();

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, "\r\n");
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            const sig, const r = try Signal.parseSignalAndReceiver(line);
            try circuit.put(r, sig);
        }

        return circuit;
    }

    const Cache = StringHashMap(u16);

    pub fn findSignal(
        circuit: Circuit,
        cache: *Cache,
        wire: []const u8,
    ) Allocator.Error!u16 {
        //std.debug.print("finding '{s}'\n", .{wire});
        if (cache.get(wire)) |sig| return sig;

        const sig = circuit.get(wire) orelse @panic("invalid wire lookup");
        switch (sig) {
            .direct => |x| {
                switch (x) {
                    .int => |i| {
                        return i;
                    },
                    .wire => |w| {
                        const s = try findSignal(circuit, cache, w);
                        try cache.put(wire, s);
                        return s;
                    },
                }
            },
            .not => |x| {
                const s = switch (x) {
                    .int => |i| ~i,
                    .wire => |w| ~(try findSignal(circuit, cache, w)),
                };
                try cache.put(wire, s);
                return s;
            },
            .lshift => |tup| {
                const left, const amt = tup;
                const s = switch (left) {
                    .int => |i| i << @intCast(amt),
                    .wire => |w| (try findSignal(circuit, cache, w)) << @intCast(amt),
                };
                try cache.put(wire, s);
                return s;
            },
            .rshift => |tup| {
                const left, const amt = tup;
                const s = switch (left) {
                    .int => |i| i >> @intCast(amt),
                    .wire => |w| (try findSignal(circuit, cache, w)) >> @intCast(amt),
                };
                try cache.put(wire, s);
                return s;
            },
            .andd => |tup| {
                const left, const right = tup;
                const s1 = switch (left) {
                    .int => |i| i,
                    .wire => |w| try findSignal(circuit, cache, w),
                };
                const s2 = switch (right) {
                    .int => |i| i,
                    .wire => |w| try findSignal(circuit, cache, w),
                };
                const s = s1 & s2;
                try cache.put(wire, s);
                return s1 & s2;
            },
            .orr => |tup| {
                const left, const right = tup;
                const s1 = switch (left) {
                    .int => |i| i,
                    .wire => |w| try findSignal(circuit, cache, w),
                };
                const s2 = switch (right) {
                    .int => |i| i,
                    .wire => |w| try findSignal(circuit, cache, w),
                };
                const s = s1 | s2;
                try cache.put(wire, s);
                return s;
            },
        }
    }

    pub fn calcP1(circuit: Circuit, cache: *Cache) Allocator.Error!u16 {
        return try findSignal(circuit, cache, "a");
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var circuit = try parseInput(gpa, input);
        defer circuit.deinit();

        var cache = Cache.init(gpa);
        defer cache.deinit();

        //std.debug.print("finished parsing\n", .{});
        const answer = try calcP1(circuit, &cache);
        try printStdout(io, "Answer for 2015-07-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var circuit = try parseInput(gpa, input);
        defer circuit.deinit();

        var cache1 = Cache.init(gpa);
        defer cache1.deinit();
        const initial_a = try calcP1(circuit, &cache1);

        try circuit.put("b", Signal.literal(initial_a));

        var cache2 = Cache.init(gpa);
        defer cache2.deinit();

        const answer = try calcP1(circuit, &cache2);
        try printStdout(io, "Answer for 2015-07-2: {d}\n", .{answer});
    }
};

pub const day08 = struct {
    const StringSize = struct {
        chars: usize,
        full: usize,

        const emptyString = StringSize{
            .chars = 0,
            .full = 2,
        };

        const zero = StringSize{
            .chars = 0,
            .full = 0,
        };

        fn plus(self: StringSize, other: StringSize) StringSize {
            return .{
                .chars = self.chars + other.chars,
                .full = self.full + other.full,
            };
        }
    };

    // assumes valid input
    fn calcString(s: []const u8) StringSize {
        var size = StringSize.emptyString;
        var i: usize = 1;
        while (i < s.len - 1) {
            if (s[i] == '\\') {
                if (s[i + 1] == 'x') {
                    size.full += 4;
                    i += 4;
                } else {
                    size.full += 2;
                    i += 2;
                }
            } else {
                size.full += 1;
                i += 1;
            }

            size.chars += 1;
        }

        return size;
    }

    pub fn calcP1(input: []const u8) usize {
        var total = StringSize.zero;
        var lines = mem.splitAny(u8, input, &std.ascii.whitespace);
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            const s = calcString(line);
            total = total.plus(s);
        }
        return total.full - total.chars;
    }

    fn calcReencoded(s: []const u8) usize {
        var total: usize = 2;

        for (s) |c| {
            if (c == '"' or c == '\\') {
                total += 2;
            } else {
                total += 1;
            }
        }

        return total;
    }

    pub fn calcP2(input: []const u8) usize {
        var p1_total = StringSize.zero;
        var p2_total: usize = 0;

        var lines = mem.splitAny(u8, input, &std.ascii.whitespace);
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            p1_total = p1_total.plus(calcString(line));
            p2_total += calcReencoded(line);
        }

        return p2_total - p1_total.full;
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP1(input);
        try printStdout(io, "Answer for 2015-08-1: {d}\n", .{answer});
    }

    pub fn part2(_: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = calcP2(input);
        try printStdout(io, "Answer for 2015-08-2: {d}\n", .{answer});
    }
};
