const std = @import("std");
const Io = std.Io;

fn waypoint_index(c: u8) u8 {
    return switch (c) {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        else => unreachable,
    };
}

fn index_waypoint(c: u8) u8 {
    return switch (c) {
        0 => 'r',
        1 => 'o',
        2 => 'y',
        3 => 'g',
        4 => 'b',
        5 => 'v',
        else => unreachable,
    };
}

fn waypoint_distance(current: u8, next: u8) u8 {
    if (next <= current) {
        return 6 - (current - next);
    } else {
        return next - current;
    }
}

fn total_distance(input: []const u8) u32 {
    var distance: u32 = 0;
    var current_waypoint_i: u8 = waypoint_index('r');

    for (input) |c| {
        const next_i = waypoint_index(c);
        const d = waypoint_distance(current_waypoint_i, next_i);
        // std.debug.print("{d} -> {d} => {d}\n", .{ current_waypoint_i, next_i, d });
        distance += d;
        current_waypoint_i = next_i;
    }

    return distance;
}

test total_distance {
    std.debug.assert(16 == total_distance("obbvb"));
    std.debug.assert(11 == total_distance("roygbv"));
    std.debug.assert(30 == total_distance("vbgyor"));
    std.debug.assert(35 == total_distance("vvvvvv"));
    std.debug.assert(32 == total_distance("rrbbyy"));
}

fn longest_distance(allocator: std.mem.Allocator, input: []const u8) !u32 {
    const Counter = std.hash_map.AutoHashMap(u8, u32);
    var counter: Counter = .init(allocator);
    defer counter.deinit();

    for (input) |c| {
        const ci = waypoint_index(c);
        counter.put(ci, (counter.get(ci) orelse 0) + 1) catch unreachable;
    }

    var optimal = try allocator.alloc(u8, input.len);
    defer allocator.free(optimal);

    var current_i: u8 = 0; // start at r always, but is the input guaranteed? we will find out!
    var optimal_i: u32 = 0;
    for (0..counter.count()) |_| {
        const w = index_waypoint(current_i);
        const c = counter.get(current_i) orelse 0;
        for (0..c) |_| {
            optimal[optimal_i] = w;
            optimal_i += 1;
        }

        var next_i = if (current_i == 0) 5 else current_i - 1;
        while ((counter.get(next_i) orelse 0) == 0) {
            next_i = if (next_i == 0) 5 else next_i - 1;
        }
        current_i = next_i;
    }

    // std.debug.print("\toptimal={s}\n", .{optimal});
    return total_distance(optimal);
}

test longest_distance {
    std.debug.assert(32 == try longest_distance(std.testing.allocator, "rybryb"));
    std.debug.assert(33 == try longest_distance(std.testing.allocator, "vrvbvg"));
    std.debug.assert(55 == try longest_distance(std.testing.allocator, "groovyyoyo"));
    std.debug.assert(103 == try longest_distance(std.testing.allocator, "roygbvroygbvroygbv"));
}

pub fn main(init: std.process.Init) !void {
    const file_path = init.minimal.args.vector[1];
    std.debug.print("{s}\n", .{file_path});

    const io = init.io;
    const input = Io.Dir.cwd().readFileAlloc(io, std.mem.span(file_path), init.gpa, .unlimited) catch unreachable;
    defer init.gpa.free(input);

    std.debug.print("---\n{s}---\n", .{input});
    const trimmed = std.mem.trim(u8, input, "\n");

    std.debug.print("distance = {d}\n", .{total_distance(trimmed)});
    std.debug.print("optimal distance = {d}\n", .{try longest_distance(init.gpa, trimmed)});
}
