const std = @import("std");
pub fn main() void {
    var x: i64 = 10;
    while (x > 0) {
        std.debug.print("{}\n", .{x});
        x = x - 1;
    }
}
