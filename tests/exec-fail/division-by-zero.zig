const std = @import("std");
pub fn main() void {
    _ = @divTrunc(42, f(42));
}
fn f(n: i64) i64 {
    if (n <= 0) {
        return n;
    }
    return f(n - 1);
}
