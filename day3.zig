const std = @import("std");
const Io = std.Io;

pub fn main(init: std.process.Init) !void {
    const file_path = init.minimal.args.vector[1];
    std.debug.print("{s}\n", .{file_path});

    const io = init.io;
    const input = Io.Dir.cwd().readFileAlloc(io, std.mem.span(file_path), init.gpa, .unlimited) catch unreachable;
    defer init.gpa.free(input);

    std.debug.print("---\n{s}---\n", .{input});
}

fn count_squares(_: []const u8) u32 {
    return 0;
}

test count_squares {
    std.debug.assert(1 == count_squares(
        \\#...#
        \\.....
        \\.....
        \\.....
        \\#...#
    ));
}
