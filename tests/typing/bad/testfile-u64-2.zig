
const std = @import("std");
pub fn main() void {
    const u: u64 = 42;
    std.debug.print("{}", .{-u});
}
