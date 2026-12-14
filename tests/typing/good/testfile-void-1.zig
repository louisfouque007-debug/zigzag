const std = @import("std");
pub fn main() void {
    foo(bar());
}
fn foo(v: void) void {
    return v;
}
fn bar() void {}
