const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{f(40, 0)});
    std.debug.print("{}\n", .{f(40, 1)});
    std.debug.print("{}\n", .{f(40, 2)});
}
fn f(x: i64, y: i64) i64 {
    return x + 2 * y;
}
