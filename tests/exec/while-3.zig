const std = @import("std");
pub fn main() void {
    var x: i64 = 0;
    while (true) {
        std.debug.print("{}\n", .{x});
        if (x == 7) {
            break;
        }
        x = x + 1;
    }
}
