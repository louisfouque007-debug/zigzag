const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{1 + 2 + 3});
    std.debug.print("{}\n", .{1 - 2 - 3});
    std.debug.print("{}\n", .{1 * 2 * 3});
    std.debug.print("{}\n", .{-(42)});
    std.debug.print("{}\n", .{1 - -(42)});
    std.debug.print("{}\n", .{1 - -42});
}
