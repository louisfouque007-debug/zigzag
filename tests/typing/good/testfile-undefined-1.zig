const std = @import("std");
pub fn main() void {
    const x: bool = undefined;
    std.debug.print("{}", .{x});
}
