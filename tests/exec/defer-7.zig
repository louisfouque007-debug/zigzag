const std = @import("std");
pub fn main() void {
    std.debug.print("{}\n", .{foo(false, 21)});
    std.debug.print("{}\n", .{foo(true, 21)});
}
fn foo(b: bool, y: i64) i64 {
    var x: i64 = 34;
    defer {
        std.debug.print("defer\n", .{});
        x = x + 3;
    }
    if (b) {
        x = x + y;
    }
    return x;
}
