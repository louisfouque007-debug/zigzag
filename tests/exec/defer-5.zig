const std = @import("std");
pub fn main() void {
    foo(false);
    foo(true);
}
fn foo(b: bool) void {
    std.debug.print("a\n", .{});
    defer std.debug.print("x\n", .{});
    if (b) { return; }
    std.debug.print("b\n", .{});
    defer std.debug.print("y\n", .{});
    std.debug.print("c\n", .{});
}
