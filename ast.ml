open Format

exception Parsing_error of string

type loc = Lexing.position * Lexing.position

type program = {
  expr: expr;
  loc: loc;
  tp: typ option ref
  }
and expr =
  | AProgram of program list
  | AFundef of (bool * string * program list * typ * program)
  | AIdent of string
  | AFun of string * program list
  | AParam of string option * typ
  | ABlock of program list
  | AReturn of program option
  | ADecl of (program * string * typ * program)
  | AConst
  | AVar
  | AIf of (program * program * program option)
  | AWhile of (program * program)
  | ABreak
  | AContinue
  | ADefer of program
  | AAssign of (string option * program)
  | APrint of string * program list
  | AInt of string
  | AUop of uop * program
  | ABop of bop * program * program
  | AUnreachable

and uop =
  | UNot
  | UNeg
 
and bop =
  | BEq
  | BNeq
  | BLt
  | BLeq
  | BGt
  | BGeq
  | BAdd
  | BOr
  | BSub
  | BMul
  | BAnd

and typ =
    | Arrow_t of typ list * typ
    | Var_t of typ
    | Void_t | Bool_t | Int_t | I64_t | U64_t | Noreturn_t
    | Invalid_t | Undefined_t

let rec ts = function
    | Arrow_t (tl, t) -> if tl = [] then ts t else 
        let h = List.hd tl in
        let tl = List.tl tl in
        sprintf "%s -> %s" (ts h) (ts (Arrow_t (tl, t)))
    | Var_t t -> sprintf "var (%s)" (ts t)
    | Void_t -> "void"
    | Bool_t -> "bool"
    | Int_t -> "int"
    | I64_t -> "i64"
    | U64_t -> "u64"
    | Noreturn_t -> "noreturn"
    | Invalid_t -> "i̴͔̒n̸͇̽v̴̫̌a̵͇͒l̴̎ͅi̴̫͋d̵̗͑"
    | Undefined_t -> "undefined"
let type_to_string = ts
