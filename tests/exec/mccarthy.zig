const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{f91(-17)});
    std.debug.print("{}\n", .{f91(10)});
    std.debug.print("{}\n", .{f91(55)});
    std.debug.print("{}\n", .{f91(100)});
    std.debug.print("{}\n", .{f91(101)});
    std.debug.print("{}\n", .{f91(102)});
}
fn f91(n: i64) i64 {
    if (n > 100) {
        return n - 10;
    }
    return f91(f91(n + 11));
}
