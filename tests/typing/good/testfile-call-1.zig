const std = @import("std");
pub fn main() void { foo(unreachable); }
fn foo(_: i64) void {}
