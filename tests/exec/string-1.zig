const std = @import("std");
pub fn main() void {
    std.debug.print("a\tb\nc\\d\n\"e\n", .{});
}
