
const std = @import("std");
pub fn main() void {
    while (true) {
        defer {
            while (true) {
                continue;
            }
        }
    }
}
