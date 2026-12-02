open Ast

let pr n s = Printf.printf "%s%s\n" (String.make (2 * n) ' ') s

let st = function
  | Void_t -> "void" | Bool_t -> "bool" | Int_t -> "int"
  | I64_t -> "i64" | U64_t -> "u64" | Noreturn_t -> "noreturn"

let so = function UNot -> "!" | UNeg -> "-"

let sb = function
  | BEq -> "==" | BNeq -> "!=" | BLt -> "<" | BLeq -> "<="
  | BGt -> ">" | BGeq -> ">=" | BAdd -> "+" | BSub -> "-"
  | BMul -> "*" | BAnd -> "and" | BOr -> "or"

let sn = function Some s -> s | None -> "_"

let rec p n = function
  | AProgram l -> pr n "Program"; List.iter (p (n + 1)) l
  | AFundef (pub, s, ps, t, b) ->
      pr n (Printf.sprintf "Fundef %s%s : %s" (if pub then "pub " else "") s (st t));
      pr (n + 1) "Params"; List.iter (p (n + 2)) ps;
      pr (n + 1) "Body"; p (n + 2) b
  | AIdent s -> pr n ("Ident " ^ s)
  | AFun (f, l) -> pr n ("Call " ^ f); List.iter (p (n + 1)) l
  | AParam (o, t) -> pr n (Printf.sprintf "Param %s : %s" (sn o) (st t))
  | ABlock l -> pr n "Block"; List.iter (p (n + 1)) l
  | AReturn None -> pr n "Return"
  | AReturn (Some e) -> pr n "Return"; p (n + 1) e
  | ADecl (k, s, t, e) ->
      pr n (Printf.sprintf "Decl %s : %s" s (st t)); p (n + 1) k; p (n + 1) e
  | AConst -> pr n "Const"
  | AVar -> pr n "Var"
  | AIf (c, b, e) ->
      pr n "If"; p (n + 1) c; p (n + 1) b;
      (match e with Some x -> pr (n + 1) "Else"; p (n + 2) x | None -> ())
  | AWhile (c, b) -> pr n "While"; p (n + 1) c; p (n + 1) b
  | ABreak -> pr n "Break"
  | AContinue -> pr n "Continue"
  | ADefer s -> pr n "Defer"; p (n + 1) s
  | AAssign (o, e) -> pr n ("Assign " ^ sn o); p (n + 1) e
  | APrint (s, l) -> pr n (Printf.sprintf "Print %S" s); List.iter (p (n + 1)) l
  | AInt s -> pr n ("Int " ^ s)
  | AUop (o, e) -> pr n ("Uop " ^ so o); p (n + 1) e
  | ABop (o, a, b) -> pr n ("Bop " ^ sb o); p (n + 1) a; p (n + 1) b
  | AUnreachable -> pr n "Unreachable"

let () =
  let n = Array.length Sys.argv in
  if n < 2 then (prerr_endline "usage: main [--parse-only] <fichier>"; exit 2);
  let c = open_in Sys.argv.(n - 1) in
  let lb = Lexing.from_channel c in
    (try p 0 (Parser.file Lexer.token lb) with
   | Lexer.Lexing_error ch ->
       Printf.eprintf "Erreur lexicale : '%c'\n" ch; exit 1
   | Parser.Error ->
       let q = lb.Lexing.lex_curr_p in
       Printf.eprintf "Erreur de syntaxe ligne %d, colonne %d\n"
         q.Lexing.pos_lnum (q.Lexing.pos_cnum - q.Lexing.pos_bol); exit 1
   | Parsing_error m -> Printf.eprintf "%s\n" m; exit 1);
  close_in c
