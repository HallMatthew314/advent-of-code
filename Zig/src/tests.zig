const std = @import("std");
const mem = std.mem;
const Allocator = mem.Allocator;
const Io = std.Io;

const aoc2015 = @import("aoc2015.zig");
const aoc2016 = @import("aoc2016.zig");
const aoc2026 = @import("aoc2026.zig");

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

// examples for 2015-02 aren't good for tests

test "2015-03-1" {
    const table = [_]struct { []const u8, usize }{
        .{ ">", 2 },
        .{ "^>v<", 4 },
        .{ "^v^v^v^v^v", 2 },
    };

    const gpa = testing.allocator;
    for (table) |tr| {
        const input, const expected = tr;
        const actual = try aoc2015.day03.calcP1(gpa, input);
        try testing.expectEqual(actual, expected);
    }
}

test "2015-03-2" {
    const table = [_]struct { []const u8, usize }{
        .{ "^v", 3 },
        .{ "^>v<", 3 },
        .{ "^v^v^v^v^v", 11 },
    };

    const gpa = testing.allocator;
    for (table) |tr| {
        const input, const expected = tr;
        const actual = try aoc2015.day03.calcP2(gpa, input);
        try testing.expectEqual(actual, expected);
    }
}

test "2015-04-1" {
    if (true) return error.SkipZigTest;

    const key = "abcdef";
    const expected: usize = 609043;
    const actual = aoc2015.day04.calcP1(key);
    try testing.expectEqual(expected, actual);
}

// no example for 2015-04-2

test "2015-05-1" {
    const input =
        \\ugknbfddgicrmopn
        \\aaa
        \\jchzalrnumimnmhp
        \\haegwjzuvuyypxyu
        \\dvszwmarrgswjxmb
    ;

    try testing.expectEqual(2, aoc2015.day05.calcP1(input));
}

test "2015-05-2" {
    const input =
        \\qjhvhtzxzqqjkmpb
        \\xxyxx
        \\uurcxstgmygtbstg
        \\ieodomkazucvgmuy
    ;

    try testing.expectEqual(2, aoc2015.day05.calcP2(input));
}

test "2015-06-1" {
    const gpa = testing.allocator;

    const table = [_]struct { []const u8, usize }{
        .{ "turn on 0,0 through 999,999", 1000 * 1000 },
        .{ "toggle 0,0 through 999,0", 1000 },
        .{ "turn off 499,499 through 500,500", 0 },
    };

    for (table) |t| {
        const input, const expected = t;

        var ins = try aoc2015.day06.parseInput(gpa, input);
        defer ins.deinit(gpa);

        try testing.expectEqual(expected, aoc2015.day06.calcP1(ins.items));
    }
}

// don't feel like testing 2015-06-2

test "2015-07-1" {
    const gpa = testing.allocator;
    const input =
        \\123 -> x
        \\456 -> y
        \\x AND y -> d
        \\x OR y -> e
        \\x LSHIFT 2 -> f
        \\y RSHIFT 2 -> g
        \\NOT x -> h
        \\NOT y -> i
    ;

    var circuit = try aoc2015.day07.parseInput(gpa, input);
    defer circuit.deinit();

    const table = [_]struct { []const u8, u16 }{
        .{ "d", 72 },
        .{ "e", 507 },
        .{ "f", 492 },
        .{ "g", 114 },
        .{ "h", 65412 },
        .{ "i", 65079 },
        .{ "x", 123 },
        .{ "y", 456 },
    };

    var cache = std.StringHashMap(u16).init(gpa);
    defer cache.deinit();

    for (table) |t| {
        const wire, const expected = t;
        const actual = aoc2015.day07.findSignal(circuit, &cache, wire);
        try testing.expectEqual(expected, actual);
    }
}

test "2015-08-1" {
    const input =
        \\""
        \\"abc"
        \\"aaa\"aaa"
        \\"\x27"
    ;

    const actual = aoc2015.day08.calcP1(input);
    try testing.expectEqual(12, actual);
}

test "2015-08-2" {
    const input =
        \\""
        \\"abc"
        \\"aaa\"aaa"
        \\"\x27"
    ;

    const actual = aoc2015.day08.calcP2(input);
    try testing.expectEqual(19, actual);
}

test "2016-01-1" {
    const table = [_]struct { []const u8, u64 }{
        .{ "R2, L3", 5 },
        .{ "R2, R2, R2", 2 },
        .{ "R5, L5, R5, R3", 12 },
    };

    for (table) |row| {
        const input, const expected = row;

        const actual = try aoc2016.day01.calcP1(input);
        try testing.expectEqual(expected, actual);
    }
}

test "2016-01-2" {
    const gpa = testing.allocator;
    const input = "R8, R4, R4, R8";
    const actual = try aoc2016.day01.calcP2(gpa, input);
    try testing.expectEqual(4, actual);
}

test "2016-02-1" {
    const input =
        \\ULL
        \\RRDDD
        \\LURDL
        \\UUUUD
    ;
    const actual = try aoc2016.day02.calcP1(input);
    try testing.expectEqual(1985, actual);
}

test "2016-02-2" {
    const input =
        \\ULL
        \\RRDDD
        \\LURDL
        \\UUUUD
    ;
    const actual = try aoc2016.day02.calcP2(input);
    try testing.expectEqual(0x5DB3, actual);
}

const TEST_INPUT201603 =
    \\101 301 501
    \\102 302 502
    \\103 303 503
    \\201 401 601
    \\202 402 602
    \\203 403 603
;

test "2016-03-1" {
    const gpa = testing.allocator;
    const actual = try aoc2016.day03.calcP1(gpa, TEST_INPUT201603);
    try testing.expectEqual(3, actual);
}

test "2016-03-2" {
    const gpa = testing.allocator;
    const actual = try aoc2016.day03.calcP2(gpa, TEST_INPUT201603);
    try testing.expectEqual(6, actual);
}

test "2016-04-1" {
    const input =
        \\aaaaa-bbb-z-y-x-123[abxyz]
        \\a-b-c-d-e-f-g-h-987[abcde]
        \\not-a-real-room-404[oarel]
        \\totally-real-room-200[decoy]
    ;

    const gpa = testing.allocator;
    const actual = try aoc2016.day04.calcP1(gpa, input);
    try testing.expectEqual(1514, actual);
}

const TEST_INPUT201606 =
    \\eedadn
    \\drvtee
    \\eandsr
    \\raavrd
    \\atevrs
    \\tsrnev
    \\sdttsa
    \\rasrtv
    \\nssdts
    \\ntnada
    \\svetve
    \\tesnvt
    \\vntsnd
    \\vrdear
    \\dvrsen
    \\enarar
;

test "2016-06-1" {
    const gpa = testing.allocator;
    const expected = "easter";
    const actual = try aoc2016.day06.calcP1(gpa, TEST_INPUT201606, expected.len);
    try testing.expectEqualSlices(u8, expected, &actual);
}

test "2016-06-2" {
    const gpa = testing.allocator;
    const expected = "advent";
    const actual = try aoc2016.day06.calcP2(gpa, TEST_INPUT201606, expected.len);
    try testing.expectEqualSlices(u8, expected, &actual);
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
    const inp =
        \\7-8
        \\6-9,8
        \\1-4,6
        \\5-7,6,2
        \\9-2,4
        \\3-1
        \\8-3
    ;

    var graph = try aoc2026.day06.Graph.parse(&gpa, inp);
    defer graph.deinit();

    try testing.expectEqual(6, graph.findCenter());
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

test "2026-08-1" {
    const gpa = testing.allocator;
    const params = aoc2026.day08.Params{
        .seed = "abcde",
        .pass_start = 60,
        .pass_len = 8,
    };

    const actual = try aoc2026.day08.calcP1(gpa, params);
    defer gpa.free(actual);

    try testing.expectEqualSlices(u8, actual, "dceacbed");
}

test "2026-09-1" {
    const gpa = testing.allocator;
    const input =
        \\...#..
        \\......
        \\F...F.
        \\L..7..
        \\......
        \\...#..
    ;

    var board = try aoc2026.day09.Board.parse(gpa, input);
    defer board.deinit(gpa);

    const actual = try aoc2026.day09.calcP1(gpa, board);
    try testing.expectEqual(290521, actual);
}

test "2026-11-01" {
    const gpa = testing.allocator;
    const input =
        \\acc = acc + 48 if acc < 460
        \\acc = 1538 - acc
        \\acc = 2109 - acc if acc > 1055
        \\acc = acc + 513
        \\acc = acc + -8 if acc > 1554
        \\acc = 3937 - acc
        \\acc = 4773 - acc if acc > 2385
        \\acc = acc + 1 if acc > 2380
        \\acc = 4765 - acc if acc < 2382
        \\acc = acc + -1 if acc < 2384
        \\acc = 4769 - acc if acc < 2385
        \\acc = acc + -359
    ;

    var instructions = try aoc2026.day11.parseInput(gpa, input);
    defer instructions.deinit(gpa);

    const actual = aoc2026.day11.calcP1(instructions.items);
    try testing.expectEqual(3545, actual);
}
