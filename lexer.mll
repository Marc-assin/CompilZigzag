{
    open Parser
    open Lexing
    exception Lexing_error of char (* ligne puis caractère *)
}

let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z' '_']
let ident = letter (letter | digit)*
let blank = [' '  '\t' '\r']
let hex_digit = digit | ['a'-'f'] | ['A'-'F']
(* let number = '-'? digit (digit | '_')*
            | '-'? "0x" hex_digit (hex_digit | '_')* *)
let number = digit (digit | '_')*
            | "0x" hex_digit (hex_digit | '_')*

rule token = parse 
    | blank { token lexbuf }
    | '\n' { Lexing.new_line lexbuf; token lexbuf }
    | "//" [^'\n']* { token lexbuf }
    | ',' { TComma }
    | '{' { TLacc }
    | '}' { TRacc }
    | '(' { TLpar}
    | ')' { TRpar}
    | ':' { TColon }
    | '=' { TEqual }
    | ';' { TSemicolon }
    | '_' { TUnder }
    | '.' { TPoint }
    | '+' { TPlus }
    | '-' { TMinus }
    | '*' { TTimes }
    | "==" { TEqq }
    | "!=" { TNeq }
    | '<' { TInf }
    | "<=" { TInfeq }
    | '>' { TSup }
    | ">=" { TSupeq }
    | '!' { TNot }
    | "break" { TBreak }
    | "continue" { TContinue }
    | "and" { TAnd }
    | "const" { TConst }
    | "defer" { TDefer }
    | "else" { TElse }
    | "fn" { TFn }
    | "if" { TIf }
    | "or" { TOr }
    | "pub" { TPub }
    | "return" { TReturn }
    | "unreachable" { TUnreachable }
    | "var" { TVar }
    | "while" { TWhile }
    | '"' (([^'"' '\\' '\n'] | "\\" ['"' 'n' 't' '\\'])* as s) '"' { TString s }
    | number as n { TInt n }
    | '@' (ident as i) { TBuiltin (i) }
    | ident as s { TIdent (s)}
    | eof { EOF }
    | _ as c { raise (Lexing_error c)}

