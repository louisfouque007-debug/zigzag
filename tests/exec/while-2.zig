const std = @import("std");
pub fn main() void {
    var x: i64 = 10;
    while (x > 0) {
        x = x - 1;
        if (x == 3 or x == 7) {
            continue;
        }
        std.debug.print("{}\n", .{x});
    }
}
