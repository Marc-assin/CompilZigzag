= Rapport de rendu de la partie 1 du projet de compilation de Zig
Descamps Marc et Landau Nathan
== Lexer
Les keywords sont des tokens du lexer, mais pas les noms de *types*, des booléens *true* et *false*, ainsi que *undefined* et *unreachable*, qui sont lexés comme des identifiants.
== Parser
Le Parser suit les règles de grammaire données dans le sujet, à ceci près que les noms types ne sont plus stockés en tant que string : on vérifie au parsing que les types correspondent aux types prédéfinis en Zigzag (car on ne peut pas définir de nouveaux types) : certaines erreurs de typage sont donc attrapées à l'analyse syntaxique.\
On a inline les opérateurs binaires pour avoir les bonnes priorités.
== Typage
Un programme étant une suite de déclarations de fonctions, on commence par ajouter à l'environnement *E* les noms de fonctions avec un type flèche. On type ensuite les contenus des fonctions, en ajoutant ses paramètres localement à E. 

On utilise une pile d'environnements, où l'environnement en haut de la pile correspond à l'environnement du scope actuel, qui est dépilé quand on en sort. 

On a défini un type #raw("Var_t of typ") qui sert à dire qu'un nom est une variable et non une constante. On s'assure qu'on n'a jamais #raw("Var_t Var_t (...)")

On a défini une comparaison #raw("<+=") qui correspond à la relation $<=$ du sujet (entre les types). Elle prend en compte les types #raw("Var") (elle les traite comme leur type sous-jacent). 

On a dû remplacer la règle $ (G tack e: "void")/(G tack e; : "void") $ par $ (G tack e: tau " " tau <="void")/(G tack e; : tau) $

Pour vérifier que les const et var sont utilisées, on a un dictionnaire global où l'on ajoute les noms lorsque déclarés, et où l'on enlève les noms lorsqu'on les utilise. De plus, si un nom était déjà dans le dictionnaire, cela veut dire qu'une déclaration dans un bloc précédent n'a pas été utilisée avant d'en sortir. On vérifie à la fin que le dictionnaire est vide.

On utilise le même système pour les assignations des var.

Pour les expressions entières littérales, on utilise le type int64 de Caml, en comparant à 0 si ce sont des u64.

On a ajouté le test :
#block(
  fill: black.transparentize(90%),
  inset: 10pt,
  radius: 5pt,
  width: 100%,
)[```zig
const std = @import("std");
pub fn main() void { _ = foo(-42); }
fn foo(u: u64) u64 { return u; }
```]


Les booléens : 0 = false, 1 = true