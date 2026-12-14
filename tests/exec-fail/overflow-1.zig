const std = @import("std");
pub fn main() void {
    var x: i64 = 0x7fff_ffff_ffff_ffff;
    std.debug.print("{}\n", .{x});
    x = x + 1;
}
