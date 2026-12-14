const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{fact(-1)});
    std.debug.print("{}\n", .{fact(0)});
    std.debug.print("{}\n", .{fact(1)});
    std.debug.print("{}\n", .{fact(10)});
}
fn fact(i: i64) i64 {
    var res: i64 = 1;
    var n: i64 = i;
    while (n > 1) {
        res = res * n;
        n = n - 1;
    }
    return res;
}
