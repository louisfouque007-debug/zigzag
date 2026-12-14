const std = @import("std");
pub fn main() void {
    f(21, 34, 55, 0);
}
fn f(x: i64, y: i64, z: i64, t: i64) void {
    if (x == 0) {
        return;
    }
    std.debug.print("{}\n", .{x});
    f(y, z, t, x);
}
