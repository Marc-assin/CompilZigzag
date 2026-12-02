
(* The type of tokens. *)

type token = 
  | TWhile
  | TVar
  | TUnreachable
  | TUnder
  | TTimes
  | TSupeq
  | TSup
  | TString of (string)
  | TStd
  | TSemicolon
  | TRpar
  | TReturn
  | TRacc
  | TPub
  | TPrint
  | TPoint
  | TPlus
  | TOr
  | TNot
  | TNeq
  | TMinus
  | TLpar
  | TLacc
  | TInt of (string)
  | TInfeq
  | TInf
  | TIf
  | TIdent of (string)
  | TFn
  | TEqual
  | TEqq
  | TElse
  | TDefer
  | TDebug
  | TContinue
  | TConst
  | TComma
  | TColon
  | TBuiltin of (string)
  | TBreak
  | TAnd
  | EOF

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val file: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.program)

module MenhirInterpreter : sig
  
  (* The incremental API. *)
  
  include MenhirLib.IncrementalEngine.INCREMENTAL_ENGINE
    with type token = token
  
end

(* The entry point(s) to the incremental API. *)

module Incremental : sig
  
  val file: Lexing.position -> (Ast.program) MenhirInterpreter.checkpoint
  
end
