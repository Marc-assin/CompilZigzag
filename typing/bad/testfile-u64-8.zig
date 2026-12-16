
const std = @import("std");
pub fn main() void { _ = foo(-42); }
fn foo(u: u64) u64 { return u; }
