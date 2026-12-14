const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{1 + 2 < 3});
    std.debug.print("{}\n", .{1 < 2 - 3});
    std.debug.print("{}\n", .{1 + 2 == 3});
    std.debug.print("{}\n", .{3 == 1 + 2});
    std.debug.print("{}\n", .{!(1 < 2)});
    std.debug.print("{}\n", .{1 < 2 and 3 < 2});
    std.debug.print("{}\n", .{1 < 2 and 3 < 4 and 5 < 6});
    std.debug.print("{}\n", .{1 >= 2 and @divTrunc(3, 0) > 0});
    std.debug.print("{}\n", .{1 < 2 or 3 < 2});
    std.debug.print("{}\n", .{1 < 2 or @divTrunc(3, 0) == 1});
    std.debug.print("{}\n", .{!true or true});
    std.debug.print("{}\n", .{!(true or true)});
}
