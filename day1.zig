const std = @import("std");
const ArrayList = std.ArrayList;
const Io = std.Io;

const Count = struct { key: u32, n: u32 };
fn desc(_: void, a: Count, b: Count) bool {
    return a.n > b.n;
}

pub fn main(init: std.process.Init) void {
    const file_path = init.minimal.args.vector[1];
    std.debug.print("{s}\n", .{file_path});

    const io = init.io;
    const input = Io.Dir.cwd().readFileAlloc(io, std.mem.span(file_path), init.gpa, .unlimited) catch unreachable;
    defer init.gpa.free(input);

    std.debug.print("---\n{s}---\n", .{input});

    const Counter = std.hash_map.AutoHashMap(u32, u32);
    var count_map: Counter = .init(init.gpa);
    defer count_map.deinit();

    var input_lines = std.mem.splitScalar(u8, input, '\n');
    while (input_lines.peek() != null) {
        const line = input_lines.next();
        if (line == null) break;
        if (line.?.len == 0) break;
        std.debug.print("'{s}'\n", .{line.?});
        const n = std.fmt.parseInt(u32, line.?, 10) catch unreachable;
        std.debug.print("\t-> {d}\n", .{n});
        count_map.put(n, (count_map.get(n) orelse 0) + 1) catch unreachable;
    }

    var count_it = count_map.iterator();
    const zero: Count = .{ .key = 1, .n = 0 };
    var top_4 = [4]Count{ zero, zero, zero, zero };
    const max: Count = .{ .key = 1, .n = std.math.maxInt(u32) };
    var bot_4 = [4]Count{ max, max, max, max };
    while (true) {
        const maybe_entry = count_it.next();
        if (maybe_entry == null) break;
        const entry = maybe_entry.?;
        const key = entry.key_ptr.*;
        const n = entry.value_ptr.*;
        std.debug.print("[key] {d} => [value] {d}\n", .{ key, n });

        if (n > top_4[3].n) {
            top_4[3] = .{ .key = key, .n = n };
            std.mem.sort(Count, &top_4, {}, desc);
        }
        std.debug.print("\tn = {d}, bot_4[0].n = {d}\n", .{ n, bot_4[0].n });
        if (n < bot_4[0].n) {
            bot_4[0] = .{ .key = key, .n = n };
            std.mem.sort(Count, &bot_4, {}, desc);
        }
    }
    std.debug.print("top_4 = {any}\n", .{top_4});
    const result = top_4[0].key * top_4[1].key * top_4[2].key;
    std.debug.print("top_3 mul = {d}\n", .{result});

    std.debug.print("bot_4 = {any}\n", .{bot_4});
    const bot_3_mul = bot_4[1].key * bot_4[2].key * bot_4[3].key;
    std.debug.print("bot_3 mul = {d}\n", .{bot_3_mul});
}
