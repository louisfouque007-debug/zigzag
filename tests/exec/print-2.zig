const std = @import("std");
pub fn main() void {
    const x: i64 = 42;
    std.debug.print("{}={}\n", .{ x, x });
}
