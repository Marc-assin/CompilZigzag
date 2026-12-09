open Ast

module Smap = Map.Make(string)

type env = typ Smap.t

exception NameError of string * loc

let check_type p =
    let add_func env fnode =
        let collect_arg_types al =
            let collect_arg_type p acc = match p with
                | {expr = AParam (_, t); loc = _} -> t::acc
                | _ -> failwith "Ca devrait être un AParam dans l'AST. Suspicieux"
            in
            List.fold_right collect_arg_types al []
        in
        match fnode.expr with
        | AFundef (_, f, al, rt, _) -> if Smap.mem f env then raise (NameError (f, fnode.loc))
                                       else Smap.add f (Arrow_t (collect_arg_types, rt)) env
        | _ -> failwith "Autre chose qu'une déclaration de fonction sous la racine de l'AST ??!?"
    in
    let init_env = function
        | {expr = AProgram (pl); loc = _} -> List.fold_left add_func Smap.empty pl
        | _ -> failwith "La racine de l'AST n'est pas de type AProgram, étrange..."
    in
    let env = init_env p in
    let check_func = function
        | {expr = AFundef (pub, fname, argl, rt, b); loc = loc} ->
            let collect_arg env = function
                | {expr = AParam (Some x, t); loc = loc} -> if Smap.mem x env then raise (NameError (x, loc))
                                                            else Smap.add x t env
                | {expr = AParam (None, t); loc = loc} -> env
                | _ -> failwith "It's a trap!"
            in
            let env = List.fold_left collect_arg env argl in
            
        | _ -> failwith "Faut se ressaisir"

