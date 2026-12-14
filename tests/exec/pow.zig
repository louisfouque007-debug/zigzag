const std = @import("std");
pub fn main() void {
    var i: i64 = 0;
    while (i < 63) {
        std.debug.print("2^{} = {}\n", .{ i, pow(2, i, 1) });
        i = i + 1;
    }
}
// x^n * y
fn pow(x: i64, n: i64, y: i64) i64 {
    if (n == 0) {
        return y;
    }
    var z: i64 = y;
    if (@rem(n, 2) == 1) {
        z = z * x;
    }
    const m: i64 = @divTrunc(n, 2);
    if (m == 0) {
        return z;
    }
    return pow(x * x, m, z);
}
