const std = @import("std");
pub fn main() void {
    print(0xFF);
    print(42);
    print(0x7fff_ffff_ffff_ffff);
    print(0x2aaa_aaaa_aaaa_aaaa);
}
fn print(i: i64) void {
    std.debug.print("i={} pop={}\n", .{ i, pop(i) });
}
fn pop(i: i64) u64 {
    if (i == 0) {
        return 0;
    }
    var p: u64 = pop(@divTrunc(i, 2));
    if (@rem(i, 2) == 1) {
        p = p + 1;
    }
    return p;
}
