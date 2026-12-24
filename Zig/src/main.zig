const std = @import("std");
const fs = std.fs;
const mem = std.mem;
const Allocator = mem.Allocator;
const process = std.process;
const Init = process.Init;
const Io = std.Io;

const aoc2015 = @import("aoc2015.zig");
const aoc2016 = @import("aoc2016.zig");
const aoc2026 = @import("aoc2026.zig");

// TODO: accept problem input from stdin?
// TODO: flag to list implemented problems
const USAGE = "Usage: zigaoc <problem> <path-to-input>";
const PROBLEM_FORMAT = "Format for problem: yyyy-dd-(1/2)";
const EXAMPLES =
    \\Example usage:
    \\    zigaoc 2015-01-1 path/to/input.txt
    \\    zigaoc 2024-14-2 input.txt
;

// caller owns returned memory
pub fn readWholeFile(arena: Allocator, io: Io, path: []const u8) ![]const u8 {
    const content = try Io.Dir.cwd().readFileAlloc(io, path, arena, .unlimited);

    // may or may not actually be needed
    if (!std.unicode.utf8ValidateSlice(content)) return AppError.Utf8Error;

    return content;
}

pub fn printStdout(io: Io, comptime fmt: []const u8, args: anytype) !void {
    var buf: [1024]u8 = undefined;
    var w = Io.File.stdout().writer(io, &buf);
    const out = &w.interface;

    try out.print(fmt, args);
    try out.flush();
}

pub fn printHelp(fd: Io.File, io: Io) Io.Writer.Error!void {
    var buf: [1024]u8 = undefined;
    var w = fd.writer(io, &buf);
    const out = &w.interface;

    try out.print("{s}\n", .{USAGE});
    try out.print("\n{s}\n", .{PROBLEM_FORMAT});
    try out.print("{s}\n", .{EXAMPLES});
    try out.flush();
}

const Problem: type =
    *const fn (Allocator, Io, []const u8) AppError!void;

const PROBLEM_TABLE = std.StaticStringMap(Problem).initComptime(.{
    .{ "2015-01-1", aoc2015.day01.part1 },
    .{ "2015-01-2", aoc2015.day01.part2 },
    .{ "2015-02-1", aoc2015.day02.part1 },
    .{ "2015-02-2", aoc2015.day02.part2 },
    .{ "2015-03-1", aoc2015.day03.part1 },
    .{ "2015-03-2", aoc2015.day03.part2 },
    .{ "2015-04-1", aoc2015.day04.part1 },
    .{ "2015-04-2", aoc2015.day04.part2 },
    .{ "2015-05-1", aoc2015.day05.part1 },
    .{ "2015-05-2", aoc2015.day05.part2 },
    .{ "2015-06-1", aoc2015.day06.part1 },
    .{ "2015-06-2", aoc2015.day06.part2 },
    .{ "2015-07-1", aoc2015.day07.part1 },
    .{ "2015-07-2", aoc2015.day07.part2 },
    .{ "2015-08-1", aoc2015.day08.part1 },
    .{ "2015-08-2", aoc2015.day08.part2 },
    .{ "2016-01-1", aoc2016.day01.part1 },
    .{ "2016-01-2", aoc2016.day01.part2 },
    // .{ "2016-02-1", aoc2016.day02.part1 },
    // .{ "2016-02-2", aoc2016.day02.part2 },
    // .{ "2016-03-1", aoc2016.day03.part1 },
    // .{ "2016-03-2", aoc2016.day03.part2 },
    // .{ "2016-04-1", aoc2016.day04.part1 },
    // .{ "2016-04-2", aoc2016.day04.part2 },
    // .{ "2016-05-1", aoc2016.day05.part1 },
    // .{ "2016-05-2", aoc2016.day05.part2 },
    // .{ "2016-06-1", aoc2016.day06.part1 },
    // .{ "2016-06-2", aoc2016.day06.part2 },
    .{ "2026-01-1", aoc2026.day01.part1 },
    .{ "2026-01-2", aoc2026.day01.part2 },
    .{ "2026-02-1", aoc2026.day02.part1 },
    .{ "2026-02-2", aoc2026.day02.part2 },
    .{ "2026-03-1", aoc2026.day03.part1 },
    .{ "2026-03-2", aoc2026.day03.part2 },
    .{ "2026-04-1", aoc2026.day04.part1 },
    .{ "2026-04-2", aoc2026.day04.part2 },
    .{ "2026-05-1", aoc2026.day05.part1 },
    .{ "2026-05-2", aoc2026.day05.part2 },
    .{ "2026-06-1", aoc2026.day06.part1 },
    .{ "2026-07-1", aoc2026.day07.part1 },
    .{ "2026-08-1", aoc2026.day08.part1 },
    .{ "2026-09-1", aoc2026.day09.part1 },
    .{ "2026-11-1", aoc2026.day11.part1 },
});

const Settings = struct {
    problem: Problem,
    input_path: []const u8,

    pub const Error = error{
        MissingProblem,
        UnknownProblem,
        MissingInput,
    };

    pub fn parse(args: process.Args) Error!Settings {
        var args_iter = args.iterate();

        // Assuming first arg is executable name
        _ = args_iter.next() orelse return Error.MissingProblem;

        const p_name = args_iter.next() orelse
            return Error.MissingProblem;
        const problem = PROBLEM_TABLE.get(p_name) orelse
            return Error.UnknownProblem;

        const input_path = args_iter.next() orelse
            return Error.MissingInput;

        return Settings{
            .problem = problem,
            .input_path = input_path,
        };
    }
};

pub const AppError = Settings.Error || Io.Dir.ReadFileAllocError || Io.Writer.Error || Allocator.Error || error{
    Utf8Error,
    WrongInputFormat,
};

pub fn fail(err: AppError, stderr: Io.File, io: Io) !noreturn {
    switch (err) {
        // misc failure cases
        error.WrongInputFormat => std.debug.print("ERROR: input file is not in the correct format for this problem\n", .{}),
        error.Utf8Error => std.debug.print("ERROR: input file is not valid UTF-8\n", .{}),

        // from Settings.Error
        error.MissingProblem => std.debug.print("ERROR: no problem name given\n", .{}),
        error.UnknownProblem => std.debug.print("ERROR: specified problem is invalid/unimplemented\n", .{}),
        error.MissingInput => std.debug.print("ERROR: no path to input file given\n", .{}),

        // from Writer.Error
        error.WriteFailed => std.debug.print("ERROR: failed to print to STDOUT\n", .{}),

        // from Allocator.Error
        error.OutOfMemory => std.debug.print("ERROR: ran out of memory while calculating solution\n", .{}),

        // everything else must be from ReadFileAllocError
        else => std.debug.print("ERROR: failed to read input file: {t}\n", .{err}),
    }

    try printHelp(stderr, io);
    process.exit(1);
}

pub fn main(init: Init) !void {
    const arena = init.arena.allocator();

    const stderr = Io.File.stderr();
    const io = init.io;

    // TODO: read input file contents to give to problem function
    const settings = if (Settings.parse(init.minimal.args)) |s|
        s
    else |err|
        try fail(err, stderr, io);

    const input = try readWholeFile(arena, io, settings.input_path);
    defer arena.free(input);

    if (settings.problem(arena, io, input)) |_| {} else |err| try fail(err, stderr, io);
}

const testing = std.testing;

test "2015-01-1" {
    const table = [_]struct { []const u8, i64 }{
        .{ "(())", 0 },
        .{ "()()", 0 },
        .{ "(((", 3 },
        .{ "(()(()(", 3 },
        .{ "))(((((", 3 },
        .{ "())", -1 },
        .{ "))(", -1 },
        .{ ")))", -3 },
        .{ ")())())", -3 },
    };

    for (0..table.len) |i| {
        const input, const exp = table[i];
        const actual = aoc2015.day01.calcP1(input);
        try testing.expectEqual(exp, actual);
    }
}

test "2015-01-2" {
    try testing.expectEqual(1, aoc2015.day01.calcP2(")"));
    try testing.expectEqual(5, aoc2015.day01.calcP2("()())"));
}

const TEST_INPUT202601 = [_]i64{
    57,
    57,
    55,
    57,
    76,
    78,
    57,
    45,
    43,
    78,
    43,
    76,
    43,
    78,
    57,
    45,
    57,
    76,
    43,
    43,
    76,
};

test "2026-01-1" {
    const gpa = testing.allocator;
    const input = TEST_INPUT202601;

    var ids = std.AutoHashMap(i64, i64).init(gpa);
    defer ids.deinit();

    for (0..input.len) |i| {
        if (ids.get(input[i])) |count| {
            try ids.put(input[i], count + 1);
        } else {
            try ids.put(input[i], 1);
        }
    }

    const expected: i64 = 186276;
    const actual = aoc2026.day01.calcP1(ids);
    try testing.expectEqual(expected, actual);
}

test "2026-01-2" {
    const gpa = testing.allocator;
    const input = TEST_INPUT202601;

    var ids = std.AutoHashMap(i64, i64).init(gpa);
    defer ids.deinit();

    for (0..input.len) |i| {
        if (ids.get(input[i])) |count| {
            try ids.put(input[i], count + 1);
        } else {
            try ids.put(input[i], 1);
        }
    }

    const expected: i64 = 193050;
    const actual = aoc2026.day01.calcP2(ids);
    try testing.expectEqual(expected, actual);
}

test "2026-02-1" {
    const table = [_]struct { []const u8, u64 }{
        .{ "roygbv", 11 },
        .{ "vbgyor", 30 },
        .{ "vvvvvv", 35 },
    };

    for (0..table.len) |ti| {
        const input, const expected = table[ti];
        const actual = aoc2026.day02.calcP1(input);
        try testing.expectEqual(actual, expected);
    }
}

test "2026-02-2" {
    const table = [_]struct { []const u8, u64 }{
        .{ "rybryb", 32 },
        .{ "vrvbvg", 33 },
        .{ "groovyyoyo", 55 },
        .{ "roygbvroygbvroygbv", 103 },
    };

    for (0..table.len) |ti| {
        const input, const expected = table[ti];
        const actual = aoc2026.day02.calcP2(input);
        try testing.expectEqual(actual, expected);
    }
}

test "2026-03-1" {
    const inputs = [_][]const u8{
        "#...#\n.....\n.....\n.....\n#...#",
        ".#..#\n.....\n.....\n.#..#\n.....",
        ".....\n.....\n.##..\n.##..\n.....",
        "#.###\n.##.#\n##.##\n.#.#.\n.##.#",
        "#..#\n.##.\n.##.\n#..#",
        "#...#\n.....\n..#.#\n.....\n#.#.#",
        "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#",
        ".##..\n.##.#\n.....\n#.##.\n..##.",
        "#.#.#\n.....\n#.#.#\n.....\n#.#.#",
        "#####\n#####\n#####\n#####\n#####",
    };
    const expected = [inputs.len]u64{ 1, 1, 1, 1, 2, 2, 2, 2, 5, 30 };

    const gpa = testing.allocator;

    for (0..inputs.len) |i| {
        const parsed = try aoc2026.day03.parseInput(gpa, inputs[i]);
        defer gpa.free(parsed);
        try testing.expectEqual(aoc2026.day03.calcP1(parsed), expected[i]);
    }
}

test "2026-03-2" {
    const inputs = [_][]const u8{
        "#...#\n.....\n.....\n.....\n#...#",
        ".#...\n....#\n.....\n#....\n...#.",
        "..#..\n.....\n#...#\n.....\n..#..",
        "....#..\n.......\n#......\n.......\n......#\n.......\n..#....",
        "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#",
        "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..",
        "#.###\n.##.#\n##.##\n.#.#.\n.##.#",
        "#######\n#######\n#######\n#######\n#######\n#######\n#######",
    };
    const expected = [inputs.len]u64{ 1, 1, 1, 1, 6, 6, 5, 196 };

    const gpa = testing.allocator;

    for (0..inputs.len) |i| {
        const parsed = try aoc2026.day03.parseInput(gpa, inputs[i]);
        defer gpa.free(parsed);
        try testing.expectEqual(expected[i], aoc2026.day03.calcP2(parsed));
    }
}

test "2026-04-1" {
    const table = [_]struct { []const u8, usize }{
        .{ "rgbrgbrgbr", 3 },
        .{ "?rv", 2 },
        .{ "o??v???y", 5 },
        .{ "??bg?v??", 4 },
        .{ "??b????", 1 },
        .{ "???", 1 },
    };

    for (0..table.len) |ti| {
        //std.debug.print("test case index {d}\n", .{ti});
        const input, const expected = table[ti];
        try testing.expectEqual(expected, aoc2026.day04.findPattern(input));
    }
}

test "2026-04-2" {
    const inp = "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r";
    try testing.expectEqual(16, aoc2026.day04.findPattern(inp));
}

test "2026-05-1" {
    const gpa = testing.allocator;
    const inp = "[9] [*9] [/2] [1->9] [oct] [bksp]";
    const actual = try aoc2026.day05.calcP1(gpa, inp);
    try testing.expectEqual(4268, actual);
}

test "2026-05-2" {
    const gpa = testing.allocator;
    const inp = "[9] [*9] [/2] [1->9] [oct] [bksp]";
    const actual = try aoc2026.day05.calcP2(gpa, inp);
    try testing.expectEqual(35332647, actual);
}

test "2026-06-1" {
    const gpa = testing.allocator;
    const input =
        \\7-8
        \\6-9,8
        \\1-4,6
        \\5-7,6,2
        \\9-2,4
        \\3-1
        \\8-3
    ;

    var graph = try aoc2026.day06.parseInput(gpa, input);
    defer graph.deinit();

    var edges: usize = 0;
    var values = graph.valueIterator();
    while (values.next()) |nbrs| {
        edges += nbrs.len;
    }
    // each edge has two instances in the graph structure
    try testing.expectEqual(12 * 2, edges);
    try testing.expectEqual(9, graph.count());

    _ = try aoc2026.day06.calcP1(gpa, graph);
}

test "2026-07-1" {
    const gpa = testing.allocator;
    const input =
        \\A is at 10606,13707
        \\B is +17,-161 from A
        \\C is -91,+60 from D
        \\E is at 10379,13888
        \\G is +0,-0 from H
        \\SHOVEL is between F and C
        \\F is at 9960,13817
        \\D is between E and B
    ;

    var locations = try aoc2026.day07.parseInput(gpa, input);
    defer locations.deinit();
    const solution = try aoc2026.day07.calcP1(locations);

    try testing.expectEqual(10185, solution.x);
    try testing.expectEqual(13797, solution.y);
}
