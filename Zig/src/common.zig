const std = @import("std");
const fmt = std.fmt;
const mem = std.mem;
const Allocator = mem.Allocator;
const AutoHashMap = std.AutoHashMap;

pub fn Point(comptime T: type) type {
    const is_float = switch (@typeInfo(T)) {
        .int => false,
        .float => true,
        else => @compileError("Point struct only supports int and float types"),
    };

    return struct {
        x: T,
        y: T,

        const Self = @This();
        const IS_FLOAT = is_float;

        pub const origin = Self{
            .x = if (IS_FLOAT) 0.0 else 0,
            .y = if (IS_FLOAT) 0.0 else 0,
        };

        pub fn fromString(input: []const u8) error{WrongInputFormat}!Self {
            const comma = mem.findScalar(u8, input, ',') orelse
                return error.WrongInputFormat;

            const x_s = input[0..comma];
            const y_s = input[comma + 1 ..];

            if (IS_FLOAT) {
                const x = if (fmt.parseFloat(T, x_s)) |f| f else |_| {
                    return error.WrongInputFormat;
                };
                const y = if (fmt.parseFloat(T, y_s)) |f| f else |_| {
                    return error.WrongInputFormat;
                };
                return Self{ .x = x, .y = y };
            } else {
                const x = if (fmt.parseInt(T, x_s, 10)) |n| n else |_| {
                    return error.WrongInputFormat;
                };
                const y = if (fmt.parseInt(T, y_s, 10)) |n| n else |_| {
                    return error.WrongInputFormat;
                };
                return Self{ .x = x, .y = y };
            }
        }

        pub fn bumpX(self: Self, dx: T) Self {
            return Self{
                .x = self.x + dx,
                .y = self.y,
            };
        }

        pub fn bumpY(self: Self, dy: T) Self {
            return Self{
                .x = self.x,
                .y = self.y + dy,
            };
        }

        pub fn add(self: Self, other: Self) Self {
            return Self{
                .x = self.x + other.x,
                .y = self.y + other.y,
            };
        }

        pub fn sub(self: Self, other: Self) Self {
            return Self{
                .x = self.x - other.x,
                .y = self.y - other.y,
            };
        }

        pub fn multScalar(self: Self, c: T) Self {
            return Self{
                .x = self.x * c,
                .y = self.y * c,
            };
        }

        pub fn midpointBetween(self: Self, other: Self) Self {
            return if (IS_FLOAT)
                Self{
                    .x = @divExact(self.x + other.x, 2),
                    .y = @divExact(self.y + other.y, 2),
                }
            else
                Self{
                    .x = @divFloor(self.x + other.x, 2),
                    .y = @divFloor(self.y + other.y, 2),
                };
        }

        pub fn reflectAcross(self: Self, other: Self) Self {
            const diff = self.sub(other);
            const ref = Self{ .x = -diff.x, .y = -diff.y };
            return ref.add(other);
        }

        pub fn negate(self: Self) Self {
            return self.reflectAcross(Self.origin);
        }
    };
}

// mem.splitAny(u8, s, &std.ascii.whitespace)
// except it's actually good
pub const SplitWSIter = struct {
    buf: []const u8,
    index: ?usize,

    const Self = SplitWSIter;

    pub fn init(buf: []const u8) Self {
        return Self{ .buf = buf, .index = 0 };
    }

    pub fn first(self: *Self) ?[]const u8 {
        std.debug.assert(self.index.? == 0);
        return self.next();
    }

    pub fn next(self: *Self) ?[]const u8 {
        var i = self.index orelse return null;

        while (i < self.buf.len and mem.findScalar(u8, &std.ascii.whitespace, self.buf[i]) != null)
            i += 1;
        if (i >= self.buf.len) {
            self.index = null;
            return null;
        }
        const start = i;
        if (mem.findAny(u8, self.buf[start..], &std.ascii.whitespace)) |e| {
            const end = e + start;
            self.index = end;
            return self.buf[start..end];
        } else {
            self.index = null;
            return self.buf[start..];
        }
    }

    pub fn peek(self: *Self) ?[]const u8 {
        const original = self.index;
        const s = self.next();
        self.index = original;
        return s;
    }

    pub fn reset(self: *Self) void {
        self.index = 0;
    }

    pub fn rest(self: *Self) []const u8 {
        const start = self.index orelse self.buf.len;
        return self.buf[start..];
    }
};

pub fn splitWhitespace(input: []const u8) SplitWSIter {
    return SplitWSIter.init(input);
}

pub fn Tally(comptime T: type) type {
    return struct {
        map: AutoHashMap(T, usize),

        const Self = @This();

        pub fn init(gpa: Allocator) Self {
            const map = AutoHashMap(T, usize).init(gpa);
            return Self{ .map = map };
        }

        pub fn deinit(self: *Self) void {
            self.map.deinit();
        }

        pub fn increment(self: *Self, value: T) Allocator.Error!void {
            if (self.map.getPtr(value)) |n| {
                n.* += 1;
            } else {
                try self.map.put(value, 1);
            }
        }
    };
}

pub fn parseIntOrWIF(
    comptime T: type,
    input: []const u8,
    base: u8,
) error{WrongInputFormat}!T {
    return if (fmt.parseInt(T, input, base)) |i|
        i
    else |_|
        error.WrongInputFormat;
}

pub fn parseFloatOrWIF(
    comptime T: type,
    input: []const u8,
) error{WrongInputFormat}!T {
    return if (fmt.fp.parseInt(T, input)) |i|
        i
    else |_|
        error.WrongInputFormat;
}
