%{
    open Ast
%}

%token TBreak
%token TStd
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
%token TDebug
%token TPrint

%nonassoc TIf
%nonassoc TElse
%left TOr
%left TAnd 
%nonassoc TEqq TNeq TSup TSupeq TInf TInfeq
%left TPlus TMinus 
%nonassoc TNeg TNot
%left TLpar

%start <Ast.program> file
%%

file : std f = fundef* EOF {AProgram(f)}

std : TConst TStd TEqual b = TBuiltin TLpar s = TString TRpar TSemicolon
        { if b = "import" && s = "std" then () else raise (Ast.Parsing_error (Format.sprintf ("Oublié d'importer std: %s|%s") b s))}

fundef : pub = TPub? TFn s = TIdent TLpar p = separated_list(TComma, param) TRpar t = type_stmt b = block 
        { AFundef ( (match pub with 
                    | Some _ -> true 
                    | None -> false), s, p, t, b)}

param :
        | b = block { b }
        | TUnder TColon t = type_stmt { AParam (None, t)}
        | s = TIdent TColon t = type_stmt { AParam (Some s, t)}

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
        { ABlock sl }

stmt : e = expr TSemicolon
        { e }
    | TReturn e = expr? TSemicolon
        { AReturn e }
    | TConst s = TIdent TColon t2 = type_stmt TEqual e = expr TSemicolon
        { ADecl (AConst, s, t2, e) }
    | TVar s = TIdent TColon t2 = type_stmt TEqual e = expr TSemicolon
        { ADecl (AVar, s, t2, e) }
    | TIf TLpar ex = expr TRpar b = block e = else_stmt?
        { AIf (ex, b, e) }
    | TWhile TLpar e = expr TRpar b = block
        { AWhile (e, b) }
    | TBreak TSemicolon
        { ABreak }
    | TContinue TSemicolon
        { AContinue }
    | TDefer s = simple_stmt
        { ADefer s}
    | s = simple_stmt
        { s }

simple_stmt : b = block
        { b }
    | TUnder TEqual e = expr TSemicolon
        { AAssign (None, e) }
    | i = TIdent TEqual e = expr TSemicolon
        { AAssign (Some i, e) }
    | TStd TPoint TDebug TPoint TPrint TLpar s = TString TComma TPoint TLacc p = separated_list(TComma, expr) TRacc TRpar TSemicolon
        { APrint (s, p) }

else_stmt : TElse b = block 
        { b }
    | TElse TIf TLpar ex = expr TRpar b = block el = else_stmt?
        { AIf (ex, b, el)}

expr :
    | i = TInt
        { AInt i }
    | i = TIdent
        { AIdent i }
    | TUnreachable
        { AUnreachable }
    | TNot e = expr 
        { AUop(UNot, e)}
    | TMinus e = expr %prec TNeg
        { AUop(UNeg, e) }
    | e1 = expr b = binop e2 = expr 
        { ABop (b, e1, e2) }
    | f = TIdent TLpar e = separated_list(TComma, expr) TRpar %prec TLpar
        { AFun (f, e)}
    | f = TBuiltin TLpar e = separated_list(TComma, expr) TRpar
        { AFun (f, e)}
    | TLpar e = expr TRpar 
        { e }

binop :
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









