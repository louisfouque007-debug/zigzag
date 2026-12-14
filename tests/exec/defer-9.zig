const std = @import("std");
pub fn main() void {
    defer {
        std.debug.print("{}\n", .{foo(42)});
    }
    std.debug.print("z\n", .{});
}
fn foo(n: i64) i64 {
    var x: i64 = n;
    defer x = x + 1;
    return x;
}
