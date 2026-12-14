const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{1 + 2 * 3});
    std.debug.print("{}\n", .{1 - 2 * 3});
    std.debug.print("{}\n", .{2 * 3 - 4 * 5});
}
