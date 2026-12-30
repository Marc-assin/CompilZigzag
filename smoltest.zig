const std = @import("std");
pub fn main() void {
    const x: bool = true;
    std.debug.print("{}\n", .{x});
}