const std = @import("std");
pub fn main() void {
    run(30);
}
fn iter(n: i64, a: i64, b: i64, xn: i64, yn: i64) bool {
    if (n == 100) {
        return true;
    }
    const xn2: i64 = mul(xn, xn);
    const yn2: i64 = mul(yn, yn);
    if (add(xn2, yn2) > of_int(4)) {
        return false;
    }
    return iter(n + 1, a, b, add(sub(xn2, yn2), a), add(mul(of_int(2), mul(xn, yn)), b));
}

fn inside(x: i64, y: i64) bool {
    return iter(0, x, y, of_int(0), of_int(0));
}

fn run(steps: i64) void {
    const xmin: i64 = of_int(-2);
    const xmax: i64 = of_int(1);
    const deltax: i64 = div(sub(xmax, xmin), of_int(2 * steps));
    const ymin: i64 = of_int(-1);
    const ymax: i64 = of_int(1);
    const deltay: i64 = div(sub(ymax, ymin), of_int(steps));
    var i: i64 = 0;
    while (i < steps) {
        const y: i64 = add(ymin, mul(of_int(i), deltay));
        var j: i64 = 0;
        while (j < 2 * steps) {
            const x: i64 = add(xmin, mul(of_int(j), deltax));
            if (inside(x, y)) {
                std.debug.print("0", .{});
            } else {
                std.debug.print("1", .{});
            }
            j = j + 1;
        }
        std.debug.print("\n", .{});
        i = i + 1;
    }
}

fn add(x: i64, y: i64) i64 {
    return x + y;
}
fn sub(x: i64, y: i64) i64 {
    return x - y;
}
fn mul(x: i64, y: i64) i64 {
    const t: i64 = x * y;
    return @divTrunc(t + 4096, 8192);
}
fn div(x: i64, y: i64) i64 {
    const t: i64 = x * 8192;
    return @divTrunc(t + @divTrunc(y, 2), y);
}
fn of_int(x: i64) i64 {
    return x * 8192;
}
