const std = @import("std");
pub fn main() void {
    var u: u64 = 0x7FFF_FFFF_FFFF_FFFF;
    std.debug.print("{}\n", .{u});
    u = u * 2;
    std.debug.print("{}\n", .{u});
    u = u + 1;
    std.debug.print("{}\n", .{u});
    u = u + 1;
    std.debug.print("{}\n", .{u});
}
