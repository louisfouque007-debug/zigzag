
const std = @import("std");
pub fn main() void {
    _ = foo();
}
fn foo() i64 {
    return unreachable;
}
