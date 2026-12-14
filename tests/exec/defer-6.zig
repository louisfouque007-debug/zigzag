const std = @import("std");
pub fn main() void {
    std.debug.print("a\n", .{});
    defer {
        std.debug.print("x\n", .{});
        defer std.debug.print("y\n", .{});
        std.debug.print("z\n", .{});
    }
    std.debug.print("b\n", .{});
    defer std.debug.print("t\n", .{});
    std.debug.print("c\n", .{});
}
