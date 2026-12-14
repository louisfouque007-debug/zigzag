
const std = @import("std");
pub fn main() void {
    _ = foo(0, 1);
}
fn foo(a: u64, b: i64) u64 {
    return a + (b + 2);
}
