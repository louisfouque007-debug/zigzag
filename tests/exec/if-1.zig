const std = @import("std");
pub fn main() void {
    var x: i64 = 0;
    if (x < 2) {
        x = 1;
    }
    std.debug.print("{}\n", .{x});
    if (x < 1) {
        return;
    }
    std.debug.print("{}\n", .{x});
    if (x < 1) {
        return;
    } else {
        x = 2;
    }
    std.debug.print("{}\n", .{x});
}
