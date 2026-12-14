const std = @import("std");
pub fn main() void {
    var i: i64 = 0;
    while (i < 32) {
        defer i = i + 1;
        var j: i64 = 0;
        while (j < 32) {
            defer j = j + 1;
            if (bwand(i, j)) {
                std.debug.print("*", .{});
            } else {
                std.debug.print(" ", .{});
            }
        }
        std.debug.print("\n", .{});
    }
}
fn bwand(x: i64, y: i64) bool {
    if (x == 0 or y == 0) {
        return true;
    }
    const b: i64 = @rem(x, 2);
    if (b == 1 and b == @rem(y, 2)) {
        return false;
    }
    return bwand(@divTrunc(x, 2), @divTrunc(y, 2));
}
