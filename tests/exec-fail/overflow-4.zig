const std = @import("std");
pub fn main() void {
    var x: i64 = -0x8000_0000_0000_0000;
    std.debug.print("{}\n", .{x});
    x = @divTrunc(x, -1);
}
