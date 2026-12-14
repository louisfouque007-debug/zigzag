
const std = @import("std");
pub fn main() void {
    const x: i64 = undefined;
    std.debug.print("{}", .{x});
}
