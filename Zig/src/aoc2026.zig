const std = @import("std");
const Io = std.Io;
const mem = std.mem;
const Allocator = mem.Allocator;
const ArrayList = std.ArrayList;
const AutoHashMap = std.hash_map.AutoHashMap;
const fmt = std.fmt;
const StringHashMap = std.hash_map.StringHashMap;

const root = @import("root");
const common = @import("common.zig");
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

pub const day03 = struct {
    pub fn parseInput(gpa: Allocator, text: []const u8) error{ WrongInputFormat, OutOfMemory }![]const []const u8 {
        const trimmed = mem.trim(u8, text, &std.ascii.whitespace);
        const row_count = mem.count(u8, trimmed, "\n") + 1;

        const rows = try gpa.alloc([]const u8, row_count);
        errdefer gpa.free(rows);

        var row_length: usize = 0;
        var it = mem.splitAny(u8, text, &std.ascii.whitespace);
        var ri: usize = 0;
        while (it.next()) |row| {
            if (row_length == 0) {
                row_length = row.len;
            } else if (row.len == 0) {
                continue; // what do you want from me
            } else if (row.len != row_length) {
                std.debug.print("mismatched row length, wanted {d} but got {d}\n", .{ row_length, row.len });
                return error.WrongInputFormat;
            }

            for (0..row.len) |i| {
                if (row[i] != '.' and row[i] != '#') {
                    std.debug.print("invalid char '{c}'\n", .{row[i]});
                    return error.WrongInputFormat;
                }
            }

            rows[ri] = row;
            ri += 1;
        }

        return rows;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const grid = try parseInput(gpa, input);
        defer gpa.free(grid);

        const answer = calcP1(grid);
        try printStdout(io, "Answer for 2026-03-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const grid = try parseInput(gpa, input);
        defer gpa.free(grid);

        const answer = calcP2(grid);
        try printStdout(io, "Answer for 2026-03-2: {d}\n", .{answer});
    }

    pub fn calcP1(grid: []const []const u8) u64 {
        var squares: u64 = 0;

        for (0..grid.len - 1) |row| {
            for (0..grid[row].len - 1) |col| {
                if (grid[row][col] == '#') {
                    // this should also stop out-of-bounds
                    const max_size = @min(
                        grid[row].len - col,
                        grid.len - row,
                    );
                    for (1..max_size) |r| {
                        if (grid[row][col + r] == '#' and grid[row + r][col] == '#' and grid[row + r][col + r] == '#') {
                            squares += 1;
                        }
                    }
                }
            }
        }

        return squares;
    }

    pub fn calcP2(grid: []const []const u8) u64 {
        var squares: u64 = 0;

        for (0..grid.len - 1) |row| {
            for (0..grid[row].len - 1) |col| {
                if (grid[row][col] == '#') {
                    const max_dx = grid[row].len - col;
                    const max_dy = grid.len - row;

                    for (0..max_dy) |dy| {
                        variant: for (1..max_dx) |dx| {
                            // these should already be in-bounds
                            const ry = row + dy;
                            const rx = col + dx;
                            if (rx >= grid[row].len) continue :variant;
                            if (dy > rx) continue :variant;
                            const bx = rx - dy;
                            const by = ry + dx;
                            if (by >= grid.len) continue :variant;

                            if (dy > col) continue :variant;
                            const lx = col - dy;
                            const ly = row + dx;
                            if (ly >= grid.len) continue :variant;

                            if (grid[ly][lx] == '#' and grid[by][bx] == '#' and grid[ry][rx] == '#') squares += 1;
                        }
                    }
                }
            }
        }

        return squares;
    }
};

pub const day04 = struct {
    // throws error or returns confirmed-safe input string
    fn validateInput(text: []const u8) error{WrongInputFormat}![]const u8 {
        const trimmed = mem.trim(u8, text, &std.ascii.whitespace);

        if (trimmed.len == 0) return error.WrongInputFormat;

        for (0..trimmed.len) |i| {
            if (mem.findScalar(u8, "?roygbv", trimmed[i]) == null)
                return error.WrongInputFormat;
        }

        return trimmed;
    }

    fn lettersMatch(x: u8, y: u8) bool {
        return x == '?' or y == '?' or x == y;
    }

    pub fn findPattern(input: []const u8) usize {
        for (1..input.len) |pattern_len| {
            check_pattern: for (0..pattern_len) |pos| {
                var i = pos + pattern_len;
                var letter = input[pos];

                while (i < input.len) {
                    if (letter == '?') {
                        letter = input[i];
                    } else if (!lettersMatch(letter, input[i])) {
                        break :check_pattern;
                    }
                    i += pattern_len;
                }
            } else {
                return pattern_len;
            }
        }

        return input.len;
    }

    pub fn part1(_: Allocator, io: Io, input: []const u8) AppError!void {
        var it = mem.splitAny(u8, input, &std.ascii.whitespace);
        var total: usize = 0;

        while (it.next()) |line| {
            if (line.len == 0) continue;
            const barcode = try validateInput(line);
            total += findPattern(barcode);
        }

        try printStdout(io, "Answer for 2026-04-1: {d}\n", .{total});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const prepped, const text_len = try prepInputP2(gpa, input);
        defer gpa.free(prepped);

        const answer = findPattern(prepped[0..text_len]);
        try printStdout(io, "Answer for 2026-04-2: {d}\n", .{answer});
    }

    // returns concatenated text and text length
    // (the rest of the slice is garbage)
    fn prepInputP2(gpa: Allocator, input: []const u8) error{ OutOfMemory, WrongInputFormat }!struct { []u8, usize } {
        const buf = try gpa.alloc(u8, input.len);
        errdefer gpa.free(buf);
        var cur: usize = 0;

        var it = mem.splitAny(u8, input, &std.ascii.whitespace);
        while (it.next()) |line| {
            if (line.len == 0) continue; // whyyyyyy
            const checked = try validateInput(line);
            @memcpy(buf[cur .. cur + checked.len], checked);
            cur += checked.len;
        }
        buf[cur] = '\n';
        return .{ buf, cur };
    }
};

pub const day05 = struct {
    const ButtonAction = enum {
        append,
        mul,
        div,
        replace,
        oct,
        bksp,
    };

    const Button = union(ButtonAction) {
        append: u64,
        mul: u64,
        div: u64,
        replace: [2]u64,
        oct: void,
        bksp: void,

        fn fromString(text: []const u8) error{WrongInputFormat}!Button {
            if (text.len == 0 or text[0] != '[' or text[text.len - 1] != ']') {
                return error.WrongInputFormat;
            }

            const label = text[1 .. text.len - 1];

            if (mem.eql(u8, "oct", label)) {
                return Button{ .oct = {} };
            } else if (mem.eql(u8, "bksp", label)) {
                return Button{ .bksp = {} };
            } else if (label.len == 1 and std.ascii.isDigit(label[0])) {
                return Button{ .append = label[0] - 48 };
            } else if (label.len == 2 and std.ascii.isDigit(label[1])) {
                const num: u64 = label[1] - 48; // prob needs intCast
                if (label[0] == '*') {
                    return Button{ .mul = num };
                } else if (label[0] == '/') {
                    if (label[1] == '0') {
                        std.debug.print("input contains a divide-by-zero button\n", .{});
                        return error.WrongInputFormat;
                    }
                    return Button{ .div = num };
                } else {
                    return error.WrongInputFormat;
                }
            } else if (label.len == 4 and mem.eql(u8, "->", label[1..3]) and std.ascii.isDigit(label[0]) and std.ascii.isDigit(label[3])) {
                return Button{ .replace = .{ label[0] - 48, label[3] - 48 } };
            } else {
                return error.WrongInputFormat;
            }
        }
    };

    const Display = struct {
        val: u64,

        const fresh = Display{ .val = 0 };

        fn pressButton(self: Display, button: Button) Display {
            // can always be made bigger if need be
            var buf: [32]u64 = @splat(0);

            switch (button) {
                .append => |d| {
                    return Display{ .val = (self.val * 10) + d };
                },
                .mul => |n| {
                    return Display{ .val = self.val * n };
                },
                .div => |n| {
                    return Display{ .val = @divFloor(self.val, n) };
                },
                .replace => |ds| {
                    const find = ds[0];
                    const rep = ds[1];

                    var old = self.val;
                    var b: usize = 0;
                    if (old == 0) b = 1;
                    while (old > 0) {
                        buf[b] = @mod(old, 10);
                        b += 1;
                        old = @divFloor(old, 10);
                    }

                    var new: u64 = 0;
                    for (0..b) |diff| {
                        new *= 10;
                        const i = b - diff - 1;
                        if (buf[i] == find) {
                            new += rep;
                        } else {
                            new += buf[i];
                        }
                    }

                    return Display{ .val = new };
                },
                .oct => {
                    var b: usize = 0;
                    var old = self.val;
                    if (old == 0) b = 1;
                    while (old > 0) {
                        buf[b] = @mod(old, 8);
                        b += 1;
                        old = @divFloor(old, 8);
                    }

                    var new: u64 = 0;
                    for (0..b) |diff| {
                        new *= 10;
                        const i = b - diff - 1;
                        new += buf[i];
                    }

                    return Display{ .val = new };
                },
                .bksp => {
                    return Display{ .val = @divFloor(self.val, 10) };
                },
            }
        }
    };

    fn parseInput(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!ArrayList(Button) {
        var buttons = ArrayList(Button).empty;
        errdefer buttons.deinit(gpa);

        var it = mem.splitAny(u8, input, &std.ascii.whitespace);
        while (it.next()) |chunk| {
            if (chunk.len == 0) continue;

            const b = try Button.fromString(chunk);
            try buttons.append(gpa, b);
        }

        return buttons;
    }

    pub fn calcP1(gpa: Allocator, input: []const u8) error{ OutOfMemory, WrongInputFormat }!u64 {
        var buttons = try parseInput(gpa, input);
        defer buttons.deinit(gpa);

        var seen: AutoHashMap(u64, void) = .init(gpa);
        defer seen.deinit();

        const zero = Display{ .val = 0 };

        // don't care lol
        for (0..buttons.items.len) |i| {
            const d1 = zero.pressButton(buttons.items[i]);
            try seen.put(d1.val, {});

            for (0..buttons.items.len) |j| {
                const d2 = d1.pressButton(buttons.items[j]);
                try seen.put(d2.val, {});

                for (0..buttons.items.len) |k| {
                    const d3 = d2.pressButton(buttons.items[k]);
                    try seen.put(d3.val, {});
                }
            }
        }

        var total: u64 = 0;
        var keys = seen.keyIterator();
        while (keys.next()) |k| {
            total += k.*;
        }

        return total;
    }

    pub fn calcP2(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!u64 {
        var buttons = try parseInput(gpa, input);
        defer buttons.deinit(gpa);

        var seen: AutoHashMap(u64, void) = .init(gpa);
        defer seen.deinit();
        try seen.put(0, {});

        var queue = ArrayList(u64).empty;
        defer queue.deinit(gpa);
        try queue.append(gpa, 0);

        var q: usize = 0;
        while (q < queue.items.len) {
            const d = Display{ .val = queue.items[q] };

            for (buttons.items) |b| {
                const v = d.pressButton(b);

                if (v.val < 10_000 and !seen.contains(v.val)) {
                    try seen.put(v.val, {});
                    try queue.append(gpa, v.val);
                }
            }

            q += 1;
        }

        var total: u64 = 0;
        var keys = seen.keyIterator();
        while (keys.next()) |k| {
            total += k.*;
        }

        return total;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP1(gpa, input);
        try printStdout(io, "Answer for 2026-05-1: {d}\n", .{answer});
    }

    pub fn part2(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const answer = try calcP2(gpa, input);
        try printStdout(io, "Answer for 2026-05-2: {d}\n", .{answer});
    }
};

pub const day06 = struct {
    const NSet = struct {
        vals: [4]?usize,

        const empty = NSet{ .vals = .{ null, null, null, null } };

        fn count(self: NSet) usize {
            var n: usize = 0;
            for (self.vals) |v| {
                if (v != null) n += 1;
            }
            return n;
        }

        fn has(self: NSet, v: usize) bool {
            for (self.vals) |n| {
                if (n == v) return true;
            }

            return false;
        }

        fn add(self: *NSet, v: usize) void {
            for (0..self.vals.len) |i| {
                if (self.vals[i] == v) return;
                if (self.vals[i] == null) {
                    self.vals[i] = v;
                    return;
                }
            }

            @panic("too many neighbors");
        }
    };

    pub const Graph = struct {
        items: AutoHashMap(usize, *NSet),
        gpa: *const Allocator,

        pub fn parse(gpa: *const Allocator, input: []const u8) error{ OutOfMemory, WrongInputFormat }!Graph {
            var self = Graph.init(gpa);
            errdefer self.deinit();

            const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
            var lines = mem.splitAny(u8, trimmed, "\r\n");
            while (lines.next()) |line| {
                if (line.len == 0) continue;

                const dash = mem.findScalar(u8, line, '-') orelse
                    return error.WrongInputFormat;

                const left = try common.parseIntOrWIF(usize, line[0..dash], 10);
                var rest = mem.splitScalar(u8, line[dash + 1 ..], ',');
                while (rest.next()) |n_s| {
                    const n = try common.parseIntOrWIF(usize, n_s, 10);
                    std.debug.print("adding edge pairs {d}-{d} and {d}-{d}\n", .{
                        left, n, n, left,
                    });
                    try self.addEdge(left, n);
                }
            }

            return self;
        }

        fn init(gpa: *const Allocator) Graph {
            return .{
                .items = AutoHashMap(usize, *NSet).init(gpa.*),
                .gpa = gpa,
            };
        }

        pub fn deinit(self: *Graph) void {
            var values = self.items.valueIterator();
            while (values.next()) |v| self.gpa.destroy(v.*);

            self.items.deinit();
            self.* = undefined;
        }

        pub fn findCenter(self: Graph) Allocator.Error!usize {
            var seen = AutoHashMap(usize, void).init(self.gpa.*);
            defer seen.deinit();

            var corners = [4]usize{ 0, 0, 0, 0 };
            var corner_iter = self.items.keyIterator();
            find_corners: for (0..corners.len) |c| {
                while (true) {
                    const k = corner_iter.next() orelse @panic("not enough corners");
                    const ns = self.items.get(k.*).?;
                    if (ns.count() == 2) {
                        corners[c] = k.*;
                        try seen.put(k.*, {});
                        continue :find_corners;
                    }
                }
            }

            std.debug.print("found corners: {any}\n", .{corners});

            var queue = ArrayList(usize).empty;
            defer queue.deinit(self.gpa.*);
            for (corners) |c| try queue.append(self.gpa.*, c);

            var q: usize = 0;

            while (true) {
                const queue_len = queue.items.len;
                if (q == queue_len) @panic("ran out of nodes");

                if (queue_len - q == 1) {
                    std.debug.print("found center: {d}\n", .{queue.items[q]});
                    return queue.items[q];
                }

                std.debug.print("checking queued items {any}\n", .{queue.items[q..queue_len]});
                while (q < queue_len) {
                    const ns = self.items.getPtr(queue.items[q]).?.*;

                    for (ns.vals) |n_or_null| {
                        if (n_or_null) |n| {
                            if (!seen.contains(n)) {
                                try seen.put(n, {});
                                try queue.append(self.gpa.*, n);
                            }
                        }
                    }

                    q += 1;
                }
            }
        }

        fn addEdge(self: *Graph, x: usize, y: usize) Allocator.Error!void {
            if (self.items.get(x)) |nset| {
                nset.add(y);
            } else {
                const nset = try self.gpa.create(NSet);
                nset.* = .empty;
                nset.add(y);
                try self.items.put(x, nset);
            }

            if (self.items.get(y)) |nset| {
                nset.add(x);
            } else {
                const nset = try self.gpa.create(NSet);
                nset.* = .empty;
                nset.add(x);
                try self.items.put(y, nset);
            }
        }
    };

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var graph = try Graph.parse(&gpa, input);
        defer graph.deinit();

        const answer = try graph.findCenter();
        try printStdout(io, "Answer for 2026-06-1: {d}\n", .{answer});
    }
};

pub const day07 = struct {
    const Point = common.Point(i64);

    const LocationType = enum {
        here,
        relative,
        between,
    };

    const Location = union(LocationType) {
        here: Point,
        relative: struct { []const u8, Point },
        between: struct { []const u8, []const u8 },
    };

    // expects line to be non-empty
    fn parseLine(
        line: []const u8,
    ) error{WrongInputFormat}!struct { []const u8, Location } {
        //std.debug.print("parsing line '{s}'\n", .{line});
        var chunks = mem.splitAny(u8, line, &std.ascii.whitespace);
        const point_name = chunks.next() orelse return error.WrongInputFormat;

        // "is"
        _ = chunks.next() orelse return error.WrongInputFormat;

        const decider = chunks.next() orelse return error.WrongInputFormat;

        if (mem.eql(u8, "at", decider)) {
            //std.debug.print("determined 'here' location\n", .{});
            const loc_string = chunks.next() orelse return error.WrongInputFormat;
            const p = try Point.fromString(loc_string);

            return .{ point_name, Location{ .here = p } };
        } else if (mem.eql(u8, "between", decider)) {
            //std.debug.print("determined 'between' location\n", .{});
            const p1 = chunks.next() orelse return error.WrongInputFormat;
            _ = chunks.next() orelse return error.WrongInputFormat; // "and"
            const p2 = chunks.next() orelse return error.WrongInputFormat;

            return .{ point_name, Location{ .between = .{ p1, p2 } } };
        } else {
            //std.debug.print("determined 'relative' location\n", .{});
            const dist = try Point.fromString(decider);
            _ = chunks.next() orelse return error.WrongInputFormat; // "from"
            const other = chunks.next() orelse return error.WrongInputFormat;

            return if (mem.eql(u8, other, "X"))
                // prankd
                .{ other, Location{ .relative = .{ point_name, dist.negate() } } }
            else
                .{ point_name, Location{ .relative = .{ other, dist } } };
        }
    }

    pub fn parseInput(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!StringHashMap(Location) {
        var locations: StringHashMap(Location) = .init(gpa);
        errdefer locations.deinit();

        var lines = mem.splitAny(u8, input, "\r\n");
        while (lines.next()) |line| {
            if (line.len == 0) continue;
            const name, const loc = try parseLine(line);
            try locations.put(name, loc);
        }

        return locations;
    }

    fn findPoint(
        name: []const u8,
        locations: StringHashMap(Location),
    ) error{WrongInputFormat}!Point {
        //std.debug.print("looking up point '{s}'\n", .{name});
        const loc = locations.get(name) orelse return error.WrongInputFormat;

        switch (loc) {
            .here => |p| {
                return p;
            },
            .relative => |s| {
                const other, const diff = s;
                const p_other = try findPoint(other, locations);
                return p_other.add(diff);
            },
            .between => |s| {
                const a, const b = s;
                const p_a = try findPoint(a, locations);
                const p_b = try findPoint(b, locations);
                return p_a.midpointBetween(p_b);
            },
        }
    }

    pub fn calcP1(locations: StringHashMap(Location)) error{WrongInputFormat}!Point {
        return findPoint("SHOVEL", locations);
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var locations = try parseInput(gpa, input);
        defer locations.deinit();

        const answer = try calcP1(locations);
        try printStdout(io, "Answer for 2026-07-1: {d},{d}\n", .{ answer.x, answer.y });
    }
};

pub const day08 = struct {
    pub const Params = struct {
        seed: []const u8,
        pass_start: usize,
        pass_len: usize,

        fn parse(input: []const u8) error{WrongInputFormat}!Params {
            var it = mem.splitAny(u8, input, &std.ascii.whitespace);
            _ = it.next() orelse return error.WrongInputFormat;
            const seed = it.next() orelse return error.WrongInputFormat;
            _ = it.next() orelse return error.WrongInputFormat;
            _ = it.next() orelse return error.WrongInputFormat;
            const start_s = it.next() orelse return error.WrongInputFormat;
            _ = it.next() orelse return error.WrongInputFormat;
            _ = it.next() orelse return error.WrongInputFormat;
            const len_s = it.next() orelse return error.WrongInputFormat;

            const start = if (fmt.parseInt(usize, start_s, 10)) |n| n else |_| return error.WrongInputFormat;
            const len = if (fmt.parseInt(usize, len_s, 10)) |n| n else |_| return error.WrongInputFormat;

            return Params{
                .seed = seed,
                .pass_start = start,
                .pass_len = len,
            };
        }

        fn calcWorkingBufferSize(self: Params) usize {
            return 2 * (self.pass_start + self.pass_len);
        }
    };

    pub fn calcP1(gpa: Allocator, params: Params) error{OutOfMemory}![]u8 {
        const answer_buf = try gpa.alloc(u8, params.pass_len);
        errdefer gpa.free(answer_buf);

        const buf = try gpa.alloc(u8, params.calcWorkingBufferSize());
        defer gpa.free(buf);

        @memcpy(buf[0..params.seed.len], params.seed);
        var cur: usize = params.seed.len;
        var n: usize = 1;
        const stop = @divFloor(buf.len, 2);

        while (cur < stop) {
            const step_end = 2 * n - 1;
            for (1..n + 1) |d| {
                buf[cur] = buf[step_end - d];
                cur += 1;
            }
            n += 1;
        }

        const ans_start = params.pass_start - 1;
        const ans_end = ans_start + params.pass_len;
        @memcpy(answer_buf, buf[ans_start..ans_end]);
        return answer_buf;
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        const params = try Params.parse(input);
        const answer = try calcP1(gpa, params);
        defer gpa.free(answer);
        try printStdout(io, "Answer for 2026-08-1: '{s}'\n", .{answer});
    }
};

pub const day09 = struct {
    const Trace = enum {
        damaged,
        obstruction,
        vertical,
        horizontal,
        tl,
        tr,
        bl,
        br,

        fn toChar(self: Trace) u8 {
            return switch (self) {
                .damaged => '.',
                .obstruction => '#',
                .vertical => '|',
                .horizontal => '-',
                .tl => 'J',
                .tr => 'L',
                .bl => '7',
                .br => 'F',
            };
        }

        fn fromChar(c: u8) ?Trace {
            return switch (c) {
                '.' => .damaged,
                '#' => .obstruction,
                '|' => .vertical,
                '-' => .horizontal,
                'J' => .tl,
                'L' => .tr,
                '7' => .bl,
                'F' => .br,
                else => null,
            };
        }

        const BIT_U = 0b1000;
        const BIT_D = 0b0100;
        const BIT_L = 0b0010;
        const BIT_R = 0b0001;

        fn fromByte(b: u8) ?Trace {
            return switch (b) {
                //0b0000 => .obstruction,
                0b0011 => .horizontal,
                0b1100 => .vertical,
                0b1010 => .tl,
                0b1001 => .tr,
                0b0110 => .bl,
                0b0101 => .br,
                else => null,
            };
        }

        fn printTime(self: Trace) usize {
            return switch (self) {
                .obstruction, .damaged => 0,
                .vertical => 2,
                .horizontal => 3,
                .br => 5,
                .bl => 7,
                .tr => 11,
                .tl => 13,
            };
        }

        // could this trace connect to the trace below it?
        fn acceptsBelow(self: Trace) bool {
            return switch (self) {
                .obstruction, .horizontal, .tl, .tr => false,
                .damaged, .vertical, .bl, .br => true,
            };
        }

        fn acceptsAbove(self: Trace) bool {
            return switch (self) {
                .obstruction, .horizontal, .bl, .br => false,
                .damaged, .vertical, .tl, .tr => true,
            };
        }

        fn acceptsLeft(self: Trace) bool {
            return switch (self) {
                .obstruction, .vertical, .tr, .br => false,
                .damaged, .horizontal, .tl, .bl => true,
            };
        }

        fn acceptsRight(self: Trace) bool {
            return switch (self) {
                .obstruction, .vertical, .tl, .bl => false,
                .damaged, .horizontal, .tr, .br => true,
            };
        }
    };

    pub const Board = struct {
        rows: [][]Trace,

        pub fn init(gpa: Allocator, n_rows: usize) Allocator.Error!Board {
            const rows = try gpa.alloc([]Trace, n_rows);
            return Board{
                .rows = rows,
            };
        }

        pub fn deinit(self: *Board, gpa: Allocator) void {
            for (self.rows) |row| gpa.free(row);
            gpa.free(self.rows);
            self.rows = undefined;
        }

        pub fn parse(
            gpa: Allocator,
            input: []const u8,
        ) error{ OutOfMemory, WrongInputFormat }!Board {
            const input_trimmed = mem.trim(u8, input, &std.ascii.whitespace);

            var n_lines: usize = 0;
            var lines = mem.splitAny(u8, input_trimmed, &std.ascii.whitespace);
            while (lines.next()) |line| {
                if (line.len > 0) n_lines += 1;
            }

            var board = try Board.init(gpa, n_lines);
            errdefer board.deinit(gpa);

            lines = mem.splitAny(u8, input_trimmed, &std.ascii.whitespace);
            for (0..board.rows.len) |r| {
                const line = lines.next() orelse return error.WrongInputFormat;
                const row = try gpa.alloc(Trace, line.len);
                errdefer gpa.free(row);

                for (0..line.len) |i| {
                    const t = Trace.fromChar(line[i]) orelse return error.WrongInputFormat;
                    row[i] = t;
                }

                board.rows[r] = row;
            }

            return board;
        }

        pub fn debugPrettyPrint(self: Board) void {
            std.debug.print("Board:\n", .{});
            var buf: [256]u8 = undefined;
            for (self.rows) |row| {
                for (0..row.len) |i| {
                    buf[i] = row[i].toChar();
                }

                std.debug.print("{s}\n", .{buf[0..row.len]});
            }
        }

        pub fn calcPrintTime(self: Board) usize {
            var time: usize = 0;

            for (0..self.rows.len) |r| {
                for (0..self.rows[r].len) |c| {
                    const f = 1 + r + (1000 * c);
                    time += self.rows[r][c].printTime() * f;
                }
            }

            return time;
        }

        // calculates what a given cell should be given its neighbors
        // returns null if not enough information
        pub fn checkTrace(self: Board, r: usize, c: usize) ?Trace {
            var bits: u8 = 0;

            if (r > 0 and self.rows[r - 1][c].acceptsBelow())
                bits ^= Trace.BIT_U;
            if (r < self.rows.len - 1 and self.rows[r + 1][c].acceptsAbove())
                bits ^= Trace.BIT_D;
            if (c > 0 and self.rows[r][c - 1].acceptsRight())
                bits ^= Trace.BIT_L;
            if (c < self.rows.len - 1 and self.rows[r][c + 1].acceptsLeft())
                bits ^= Trace.BIT_R;

            if (Trace.fromByte(bits)) |t| return t;

            if (bits & Trace.BIT_U != 0 and self.rows[r - 1][c] == .damaged)
                bits ^= Trace.BIT_U;
            if (bits & Trace.BIT_D != 0 and self.rows[r + 1][c] == .damaged)
                bits ^= Trace.BIT_D;
            if (bits & Trace.BIT_L != 0 and self.rows[r][c - 1] == .damaged)
                bits ^= Trace.BIT_L;
            if (bits & Trace.BIT_R != 0 and self.rows[r][c + 1] == .damaged)
                bits ^= Trace.BIT_R;

            return Trace.fromByte(bits);
        }
    };

    const Point = common.Point(usize);

    pub fn calcP1(gpa: Allocator, board: Board) Allocator.Error!usize {
        //std.debug.print("board should be {d} tall and {d} across\n", .{ board.rows.len, board.rows[0].len });

        //board.debugPrettyPrint();
        //std.debug.print("^^Starting board^^\n", .{});
        var updates_made = false;
        var queue = ArrayList(Point).empty;
        defer queue.deinit(gpa);

        for (0..board.rows.len) |r| {
            for (0..board.rows[r].len) |c| {
                if (board.rows[r][c] != .damaged) continue;

                if (board.checkTrace(r, c)) |t| {
                    board.rows[r][c] = t;
                    updates_made = true;
                } else {
                    try queue.append(gpa, Point{ .x = c, .y = r });
                }
            }
        }

        //board.debugPrettyPrint();
        var q: usize = 0;
        while (updates_made) {
            //std.debug.print("checking queue at len={d}\n", .{queue.items.len});
            updates_made = false;

            const queue_end = queue.items.len;
            while (q < queue_end) {
                const r = queue.items[q].y;
                const c = queue.items[q].x;

                if (board.checkTrace(r, c)) |t| {
                    board.rows[r][c] = t;
                    updates_made = true;
                } else {
                    try queue.append(gpa, queue.items[q]);
                }

                q += 1;
            }

            //board.debugPrettyPrint();
        }

        return board.calcPrintTime();
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var board = try Board.parse(gpa, input);
        defer board.deinit(gpa);

        const answer = try calcP1(gpa, board);
        try printStdout(io, "Answer for 2026-09-1: {d}\n", .{answer});
    }
};

pub const day11 = struct {
    const Op = enum {
        add,
        sub,
    };

    const ConditionTag = enum {
        none,
        lt,
        gt,
    };

    const Condition = union(ConditionTag) {
        none: void,
        lt: i64,
        gt: i64,

        fn fromString(input: []const u8) error{WrongInputFormat}!Condition {
            if (input.len == 0) return Condition{ .none = {} };

            //std.debug.print("trying to parse condition from '{s}'\n", .{input});
            const prefix = "if acc ";
            if (!mem.startsWith(u8, input, prefix))
                return error.WrongInputFormat;

            const after_start = input[prefix.len..];
            var chunks = mem.splitAny(u8, after_start, &std.ascii.whitespace);
            const sign = chunks.next() orelse return error.WrongInputFormat;
            const val_s = chunks.next() orelse return error.WrongInputFormat;
            const val = try common.parseIntOrWIF(i64, val_s, 10);
            return switch (sign[0]) {
                '<' => Condition{ .lt = val },
                '>' => Condition{ .gt = val },
                else => error.WrongInputFormat,
            };
        }
    };

    const Instruction = struct {
        op: Op,
        val: i64,
        cond: Condition,

        fn fromString(input: []const u8) error{WrongInputFormat}!Instruction {
            //std.debug.print("trying to parse '{s}'\n", .{input});
            const prefix = "acc = ";
            if (!mem.startsWith(u8, input, prefix))
                return error.WrongInputFormat;

            const after_start = input[prefix.len..];
            var chunks = mem.splitAny(u8, after_start, &std.ascii.whitespace);
            const left = chunks.next() orelse return error.WrongInputFormat;
            const op = chunks.next() orelse return error.WrongInputFormat;
            const right = chunks.next() orelse return error.WrongInputFormat;

            const cond = try Condition.fromString(chunks.rest());

            //std.debug.print("here\n", .{});
            switch (op[0]) {
                '+' => {
                    const val = try common.parseIntOrWIF(i64, right, 10);
                    return Instruction{
                        .op = .add,
                        .val = val,
                        .cond = cond,
                    };
                },
                '-' => {
                    const val = try common.parseIntOrWIF(i64, left, 10);
                    return Instruction{
                        .op = .sub,
                        .val = val,
                        .cond = cond,
                    };
                },
                else => {
                    return error.WrongInputFormat;
                },
            }
        }

        fn compute(self: Instruction, acc: i64) i64 {
            switch (self.cond) {
                .none => {},
                .lt => |x| {
                    if (acc >= x) return acc;
                },
                .gt => |x| {
                    if (acc <= x) return acc;
                },
            }

            return switch (self.op) {
                .add => acc + self.val,
                .sub => self.val - acc,
            };
        }
    };

    pub fn parseInput(
        gpa: Allocator,
        input: []const u8,
    ) error{ OutOfMemory, WrongInputFormat }!ArrayList(Instruction) {
        var instructions = ArrayList(Instruction).empty;
        errdefer instructions.deinit(gpa);

        const trimmed = mem.trim(u8, input, &std.ascii.whitespace);
        var lines = mem.splitAny(u8, trimmed, "\r\n");
        while (lines.next()) |line| {
            if (line.len == 0) continue;

            const inst = try Instruction.fromString(line);
            try instructions.append(gpa, inst);
        }

        return instructions;
    }

    fn runProgram(init: i64, instructions: []const Instruction) i64 {
        var acc = init;

        for (instructions) |inst|
            acc = inst.compute(acc);

        return acc;
    }

    pub fn calcP1(instructions: []const Instruction) i64 {
        return runProgram(2026, instructions);
    }

    pub fn part1(gpa: Allocator, io: Io, input: []const u8) AppError!void {
        var insts = try parseInput(gpa, input);
        defer insts.deinit(gpa);

        const answer = calcP1(insts.items);
        try printStdout(io, "Answer for 2026-11-01: {d}\n", .{answer});
    }
};
