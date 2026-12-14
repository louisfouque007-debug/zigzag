const std = @import("std");
pub fn main() void {
    var x: i64 = 42;
    while (true) {
        defer {
            while (true) {
                x = x + 1;
                break;
            }
            std.debug.print("{}\n", .{x});
        }
        if (x == 50) {
            break;
        }
    }
}
