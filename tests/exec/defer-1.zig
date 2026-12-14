const std = @import("std");
pub fn main() void {
    var x: i64 = 0;
    {
        defer x = 1;
        std.debug.print("{}\n", .{x});
        x = 2;
        std.debug.print("{}\n", .{x});
    }
    std.debug.print("{}\n", .{x});
}
