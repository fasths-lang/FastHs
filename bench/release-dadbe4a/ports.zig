const std = @import("std");
fn fib(n: u64) u64 {
    if (n < 2) return n;
    return fib(n - 1) + fib(n - 2);
}
const Step = struct { x: u64, count: u64 };
pub fn main() !void {
    var args = std.process.args();
    _ = args.next();
    const job = args.next() orelse return error.BadArgument;
    var buf: [32]u8 = undefined;
    const text = try std.io.getStdIn().reader().readUntilDelimiter(&buf, '\n');
    const n = try std.fmt.parseInt(u64, text, 10);
    var result: u64 = 0;
    if (std.mem.eql(u8, job, "fib")) {
        result = fib(n);
    } else if (std.mem.eql(u8, job, "loop")) {
        var i = n;
        while (i > 0) : (i -= 1) result += (i % 7) * i;
    } else if (std.mem.eql(u8, job, "adt")) {
        var i = n;
        while (i > 0) : (i -= 1) {
            var st = Step{ .x = i, .count = 0 };
            while (st.x > 1) : (st.count += 1) {
                st.x = if (st.x % 2 == 0) st.x / 2 else 3 * st.x + 1;
            }
            result = @max(result, st.count);
        }
    } else if (std.mem.eql(u8, job, "lists")) {
        for (0..40) |k| {
            var i = n -| k;
            while (i > 0) : (i -= 1) {
                const x = i * 3;
                if (x % 2 == 0) result += x;
            }
        }
    } else return error.BadArgument;
    try std.io.getStdOut().writer().print("{d}\n", .{result});
}
