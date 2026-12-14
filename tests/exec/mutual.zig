const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{even(17)});
    std.debug.print("{}\n", .{even(18)});
    std.debug.print("{}\n", .{even(19)});
    std.debug.print("{}\n", .{odd(17)});
    std.debug.print("{}\n", .{odd(18)});
    std.debug.print("{}\n", .{odd(19)});
}
fn even(n: i64) bool {
    if (n == 0) {
        return true;
    }
    return odd(n - 1);
}
fn odd(n: i64) bool {
    if (n == 0) {
        return false;
    }
    return even(n - 1);
}
