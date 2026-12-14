const std = @import("std");
pub fn main() void {
    var u: u64 = 0x1_0000_0000;
    std.debug.print("{}\n", .{u});
    u = u * u;
    std.debug.print("{}\n", .{u});
}
