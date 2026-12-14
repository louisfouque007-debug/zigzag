
const std = @import("std");
pub fn main() void { _ = foo(21, 21); }
fn foo(u: u64, i: i64) i64 { return u+i; }
