const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{foo(false)});
    std.debug.print("{}\n", .{foo(true)});
}
fn foo(b: bool) i64 {
    defer {
        std.debug.print("defer a\n", .{});
    }
    if (b) {
        defer {
            std.debug.print("defer b\n", .{});
        }
        return 34;
    }
    std.debug.print("hello\n", .{});
    return 55;
}
