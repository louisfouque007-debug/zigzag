const std = @import("std");
pub fn main() void {
    var n: u64 = 0;
    while (n <= 10) {
        var k: u64 = 0;
        while (k <= n) {
            std.debug.print("{} ", .{comb(n, k)});
            k = k + 1;
        }
        n = n + 1;
        std.debug.print("\n", .{});
    }
}
fn comb(n: u64, k: u64) u64 {
    if (k == 0 or k == n) {
        return 1;
    }
    return comb(n - 1, k - 1) + comb(n - 1, k);
}
