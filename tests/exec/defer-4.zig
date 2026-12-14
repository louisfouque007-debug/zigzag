const std = @import("std");
pub fn main() void {
    {
        std.debug.print("maintenant\n", .{});
        defer std.debug.print("de\n", .{});
        defer std.debug.print("sens\n", .{});
        std.debug.print("je\n", .{});
        {
            std.debug.print("comprends\n", .{});
            defer std.debug.print("le\n", .{});
            std.debug.print("mieux\n", .{});
        }
    }
    std.debug.print("defer\n", .{});
}
