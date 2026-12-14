const std = @import("std");
pub fn main() void { f(41, 42); }
fn f(a: i64, _: i64) void { a = a + 1; }
