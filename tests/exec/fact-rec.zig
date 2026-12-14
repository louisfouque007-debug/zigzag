const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{fact(-1)});
    std.debug.print("{}\n", .{fact(0)});
    std.debug.print("{}\n", .{fact(1)});
    std.debug.print("{}\n", .{fact(10)});
}
fn fact(n: i64) i64 {
    if (n <= 1) {
        return 1;
    }
    return n * fact(n - 1);
}
