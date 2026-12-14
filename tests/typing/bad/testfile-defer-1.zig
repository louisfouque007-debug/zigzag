const std = @import("std");
pub fn main() void {
    var x: i64 = 0;
    defer x = x + y;
    const y: i64 = 42;
}
