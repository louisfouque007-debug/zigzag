const std = @import("std");
pub fn main() void {
    var x: i64 = -0xffff_ffff;
    std.debug.print("{}\n", .{x});
    x = x * x;
}
