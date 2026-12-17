# CompilZigzag
Compilateur Zigzag

== Choix d'implémentation
Les entiers restent stockés comme des strings jusqu'au typage. Lorsqu'il y a besoin d'évalluer une expression au typage, on les convertit en int64. 

Le Parser suit les règles de grammaire données dans le sujet, à ceci près que les noms types ne sont plus stockés en tant que string. Certaines erreurs de typage (utilisant des types non définis en Zigzag) sont donc attrapées à l'analyse syntaxique. 

Pour le typage de return;, continue;, et autres, on a considéré que la règle "G\tack e: void / G\tack e; : void" était "G\tack e: tau  tau <= void / G\tack e; : void" (on accepte noreturn et void).

On a ajouté le test :
```zig
const std = @import("std");
pub fn main() void { _ = foo(-42); }
fn foo(u: u64) u64 { return u; }
```