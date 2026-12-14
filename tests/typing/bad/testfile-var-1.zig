const std = @import("std");
pub fn main() void {
    var x: i64 = 42;
    std.debug.print("{}\n", .{x});
}
