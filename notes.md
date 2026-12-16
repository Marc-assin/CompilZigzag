typing/good/testfile-undefined-1.zig -> on catch le print d'undefined au typage
on catch les var x: t = ... où t est pas un des types valides au parsing (on ne peut pas définir de nouveaux types)
on a du remplacer la regle "G\tack e: void / G\tack e; : void" par "G\tack e: tau  tau <= void / G\tack e; : void"
on a ajouté le test :
```zig
const std = @import("std");
pub fn main() void { _ = foo(-42); }
fn foo(u: u64) u64 { return u; }
```
