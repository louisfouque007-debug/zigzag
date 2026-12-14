const std = @import("std");
pub fn main() void {
    var x: i64 = 0;
    while (x < 10) {
        defer {
            std.debug.print("defer x={}\n", .{x});
            x = x + 1;
        }
        if (@rem(x, 2) == 0) {
            continue;
        }
        std.debug.print("{}\n", .{x});
        if (x == 7) {
            return;
        }
    }
    std.debug.print("{}\n", .{x});
}
