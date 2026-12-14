const std = @import("std");
pub fn main() void {
    f(41, 42);
    f(42, 41);
}
fn f(a: i64, _: i64) void {
    std.debug.print("{}\n", .{a});
}
