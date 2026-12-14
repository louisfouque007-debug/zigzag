const std = @import("std");
pub fn main() void { _ = foo(); }
fn foo() u64 { return 4 - 8 + 20; }
