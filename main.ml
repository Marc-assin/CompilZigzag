
(* Fichier principal de l'interprète mini-Turtle *)

open Format
open Lexing
open Typage

(* Option de compilation, pour s'arrêter à l'issue du parser *)
let parse_only = ref false
let type_only = ref false

(* Nom du fichier source *)
let ifile = ref ""

let set_file f s = f := s

(* Les options du compilateur que l'on affiche avec --help *)
let options =
    ["--parse-only", Arg.Set parse_only,
    "  Pour ne faire uniquement que la phase d'analyse syntaxique";
    "--type-only", Arg.Set type_only,
    "  Pour s'arrêter après l'analyse sémantique (typage)"]

let usage = "usage: mini-turtle [option] file.logo"

(* localise une erreur en indiquant la ligne et la colonne *)
let localisation pos =
    let l = pos.pos_lnum in
    let c = pos.pos_cnum - pos.pos_bol + 1 in
    eprintf "File \"%s\", line %d, characters %d-%d:\n" !ifile l (c-1) c

let err l err_s = let d, f = l in (localisation d; eprintf "%s" err_s; exit 1)

let () =
    (* Parsing de la ligne de commande *)
    Arg.parse options (set_file ifile) usage;

  (* On vérifie que le nom du fichier source a bien été indiqué *)
  if !ifile="" then begin eprintf "Aucun fichier à compiler\n@?"; exit 1 end;

  (* Ce fichier doit avoir l'extension .logo *)
  if not (Filename.check_suffix !ifile ".zig") then begin
      eprintf "Le fichier d'entrée doit avoir l'extension .zig\n@?";
    Arg.usage options usage;
    exit 1
  end;

  (* Ouverture du fichier source en lecture *)
  let f = open_in !ifile in

  (* Création d'un tampon d'analyse lexicale *)
  let buf = Lexing.from_channel f in

  try
      (* Parsing: la fonction  Parser.prog transforme le tampon lexical en un
       arbre de syntaxe abstraite si aucune erreur (lexicale ou syntaxique)
       n'est détectée.
       La fonction Lexer.token est utilisée par Parser.prog pour obtenir
       le prochain token. *)
    let p = Parser.file Lexer.token buf in
    close_in f;

    (* On s'arrête ici si on ne veut faire que le parsing *)
    if !parse_only then exit 0;
    (* Interp.prog p *)
    Typage.check_type p;
    if !type_only then exit 0;
    
  with
    | Lexer.Lexing_error c ->
            (* Erreur lexicale. On récupère sa position absolue et
       on la convertit en numéro de ligne *)
            localisation (Lexing.lexeme_start_p buf);
    eprintf "Erreur lexicale: %c@." c;
    exit 1
    | Parser.Error ->
            localisation (Lexing.lexeme_start_p buf);
            exit 1
    (*  | Parsing_error m -> Printf.eprintf "%s\n" m; exit 1; *)
    | Ast.Parsing_error s ->
            (* Erreur syntaxique. On récupère sa position absolue et on la
       convertit en numéro de ligne *)
            localisation (Lexing.lexeme_start_p buf);
            eprintf "%s@." s;
            exit 1
    | MainNotPub (l) ->
        err l "Main function is not public\n"
    | NameError (s, l) ->
        err l (sprintf "Error: name '%s' is already defined\n" s)
    | UndefinedNameError (s, l) ->
        err l (sprintf "Error: undefined name '%s'\n" s)
    | ArgtypeNotMatch l ->
        err l (sprintf "Error: argument types do not match the function parameters\n")
    | NotAFunction l ->
        err l (sprintf "Error: this expression is not a function\n")
    | InvalidReturnType (a, b, l) ->
        err l (sprintf "Error: invalid return type: expected %s but got %s\n" (Ast.ts a) (Ast.ts b))
    | InvalidStmtType (a, l) ->
        err l (sprintf "Error: invalid statement type: expected <= void but got %s\n" (Ast.ts a))
    | IncorrectArgsNumber (a, b, l) ->
        err l (sprintf "Error: incorrect number of arguments : expected %d but got %d\n" a b)
    | IncompatibleExpressionType (a, b, l) ->
        err l (sprintf "Error: incompatible expression types: %s and %s\n" (Ast.ts a) (Ast.ts b))
    | ConditionNotBool (t, l) ->
        err l (sprintf "Error: condition must be of type bool but has type %s\n" (Ast.ts t))
    | IncompatibleElseType (a, b, l) ->
        err l (sprintf "Error: the if branch has type %s but the else branch has type %s\n" (Ast.ts a) (Ast.ts b))
    | DeferNotVoid (t, l) ->
        err l (sprintf "Error: deferred expression must be void but has type %s\n" (Ast.ts t))
    | FormatStringError l ->
        err l (sprintf "Error: invalid format string\n")
    | OperandTypeError (t, l) ->
        err l (sprintf "Error: invalid operand type %s\n" (Ast.ts t))
    | TwoOperandTypeError (a, b, l) ->
        err l (sprintf "Error: invalid operand types %s and %s\n" (Ast.ts a) (Ast.ts b))
    | IntTypeError (l) -> 
        err l "Error: Tried to use a negative number as a u64\n"
    | NotInLoop l ->
        err l "Error: Tried to break or continue while not inside a loop since the last defer\n"
    | ReturnInDefer l ->
        err l "Error: Tried to return while inside a defer\n"
    | ConstAssign (s, l) ->
        err l (sprintf "Error: Tried to assign %s, but %s a constant \n" s s)
    | UnusedName (s, l) ->
        err l (sprintf "Error: Never used %s\n" s)
    | UnassignedVar (s, l) ->
        err l (sprintf "Error: Never assigned %s\n" s)
    | UnreachableCode (l) ->
        err l "Error: Unreachable code\n"
