%{
    open Ast
%}

%token TBreak
%token EOF
%token TContinue
%token TAnd
%token TConst
%token TDefer
%token TElse
%token TFn
%token TIf
%token TOr
%token TPub
%token TReturn
%token TUnreachable
%token TVar
%token TWhile
%token TComma
%token TRpar
%token TLpar
%token TRacc
%token TLacc
%token TColon
%token TEqual
%token TSemicolon
%token TUnder
%token TPoint
%token TPlus
%token TMinus 
%token TTimes
%token TEqq 
%token TNeq
%token TInf 
%token TInfeq 
%token TSup 
%token TSupeq 
%token TNot
%token <string> TBuiltin
%token <string> TIdent
%token <string> TString
%token <string> TInt

%left TOr
%left TAnd
%nonassoc TEqq TNeq TSup TSupeq TInf TInfeq
%left TPlus TMinus
%left TTimes
%nonassoc TNeg TNot

%start <Ast.program> file
%%

file : std f = fundef* EOF {{expr = AProgram(f); loc = $loc; tp = ref None}}

std : TConst st = TIdent TEqual b = TBuiltin TLpar s = TString TRpar TSemicolon
        { if b = "import" && s = "std" && st = "std" then () else raise (Ast.Parsing_error (Format.sprintf ("Module std mal importé. Devrait être \"const std = @import(\"std\");")))}

fundef : pub = TPub? TFn s = TIdent TLpar p = separated_list(TComma, param) TRpar t = type_stmt b = block 
        { {expr = AFundef ( (match pub with
                    | Some _ -> true
                    | None -> false), s, p, t, b); loc = $loc; tp = ref None}}

param :
        (* | b = block { b } *)
        | TUnder TColon t = type_stmt { {expr = AParam (None, t); loc = $loc; tp = ref None} }
        | s = TIdent TColon t = type_stmt { {expr = AParam (Some s, t); loc = $loc; tp = ref None} }

type_stmt : s = TIdent
        { match s with
            | "void" -> Void_t
            | "bool" -> Bool_t
            | "i64" -> I64_t
            | "u64" -> U64_t
            | "noreturn" -> Noreturn_t
            | _ -> raise (Ast.Parsing_error (Format.sprintf "\"%s\" is not a type." s))
        }

block : TLacc sl = stmt* TRacc
        { {expr = ABlock sl; loc = $loc; tp = ref None} }

stmt : e = expr TSemicolon
        { e }
    | TReturn e = expr? TSemicolon
        { {expr = AReturn e; loc = $loc; tp = ref None} }
    | TConst s = TIdent TColon t2 = type_stmt TEqual e = expr TSemicolon
        { {expr = ADecl ({expr = AConst; loc = $loc; tp = ref None}, s, t2, e); loc = $loc; tp = ref None} }
    | TVar s = TIdent TColon t2 = type_stmt TEqual e = expr TSemicolon
        { {expr = ADecl ({expr = AVar; loc = $loc; tp = ref None}, s, t2, e); loc = $loc; tp = ref None} }
    | TIf TLpar ex = expr TRpar b = block e = else_stmt?
        { {expr = AIf (ex, b, e); loc = $loc; tp = ref None} }
    | TWhile TLpar e = expr TRpar b = block
        { {expr = AWhile (e, b); loc = $loc; tp = ref None} }
    | TBreak TSemicolon
        { {expr = ABreak; loc = $loc; tp = ref None} }
    | TContinue TSemicolon
        { {expr = AContinue; loc = $loc; tp = ref None} }
    | TDefer s = simple_stmt
        { {expr = ADefer s; loc = $loc; tp = ref None} }
    | s = simple_stmt
        { s }

simple_stmt : b = block
        { b }
    | TUnder TEqual e = expr TSemicolon
        { {expr = AAssign (None, e); loc = $loc; tp = ref None} }
    | i = TIdent TEqual e = expr TSemicolon
        { {expr = AAssign (Some i, e); loc = $loc; tp = ref None} }
    | st = TIdent TPoint d = TIdent TPoint pr = TIdent TLpar s = TString TComma TPoint TLacc p = separated_list(TComma, expr) TRacc TRpar TSemicolon
        { if (st = "std") && (d = "debug") && (pr = "print") then {expr = APrint (s, p); loc = $loc; tp = ref None} else raise (Ast.Parsing_error (Format.sprintf "\"%s.%s.%s\" is not \"std.debug.print\"." st d pr))}

else_stmt : TElse b = block 
        { {expr = b.expr; loc = $loc; tp = ref None} }
    | TElse TIf TLpar ex = expr TRpar b = block el = else_stmt?
        { {expr = AIf (ex, b, el); loc = $loc; tp = ref None} }

expr :
    | i = TInt
        { {expr = AInt i; loc = $loc; tp = ref None} }
    | i = TIdent
        { {expr = AIdent i; loc = $loc; tp = ref None} }
    | TUnreachable
        { {expr = AUnreachable; loc = $loc; tp = ref None} }
    | TNot e = expr 
        { {expr = AUop(UNot, e); loc = $loc; tp = ref None} }
    | TMinus e = expr %prec TNeg
        { {expr = AUop(UNeg, e); loc = $loc; tp = ref None} }
    | e1 = expr b = binop e2 = expr 
        { {expr = ABop (b, e1, e2); loc = $loc; tp = ref None} }
    | f = TIdent TLpar e = separated_list(TComma, expr) TRpar
        { {expr = AFun (f, e); loc = $loc; tp = ref None} }
    | f = TBuiltin TLpar e = separated_list(TComma, expr) TRpar
        { {expr = AFun (f, e); loc = $loc; tp = ref None}}
    | TLpar e = expr TRpar 
        { {expr = e.expr; loc = $loc; tp = ref None} }

%inline binop :
    TEqq
        { BEq }
    | TNeq
        { BNeq }
    | TInf
        { BLt }
    | TInfeq
        { BLeq }
    | TSup
        { BGt }
    | TSupeq
        { BGeq }
    | TPlus
        { BAdd }
    | TMinus 
        { BSub }
    | TTimes
        { BMul }
    | TAnd 
        { BAnd }
    | TOr 
        { BOr }









