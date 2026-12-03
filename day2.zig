const std = @import("std");
const Io = std.Io;

fn waypoint_index(c: u8) u8 {
    // std.debug.print("[waypoint_index] c = {c}\n", .{c});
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
        if (c == '\n') break;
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
}

pub fn main(init: std.process.Init) void {
    const file_path = init.minimal.args.vector[1];
    std.debug.print("{s}\n", .{file_path});

    const io = init.io;
    const input = Io.Dir.cwd().readFileAlloc(io, std.mem.span(file_path), init.gpa, .unlimited) catch unreachable;
    defer init.gpa.free(input);

    std.debug.print("---\n{s}---\n", .{input});

    const distance = total_distance(input);

    std.debug.print("distance = {d}\n", .{distance});
}
