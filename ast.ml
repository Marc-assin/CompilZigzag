exception Parsing_error of string

type loc = Lexing.position * Lexing.position

type program = {
    expr: expr;
    loc: loc;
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
  | BSub
  | BMul
  | BAnd
  | BOr

and typ =
    Arrow_t of typ list * typ |
    Var_t of typ |
    Void_t | Bool_t | Int_t | I64_t | U64_t | Noreturn_t
