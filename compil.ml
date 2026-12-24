open Ast
open Printf

module Smap = Map.Make(String)
(* J'ai pas trouvé de meilleur nom *)
let nbr_str = ref (-1) 
let str_list = ref []

let zig_print_mul f rsp var_heights fs argl =
    (*  var_height : Smap contenant l'emplacement des variables sur la pile depuis le début
    fs : chaîne formattée avec les {}
    argl : liste d'arguments de type program *)
    let zig_print_solo str = function 
        | { expr = AIdent i; loc } -> 
            (* On récupère la variable et la place dans %rsi *)
            str_list := ("%%d"^str)::!str_list;
            incr nbr_str;
            fprintf f "\tmovq %d(%%rsp), %%rsi\n\tmov $str%d, %%rdi\n\tcall my_printf\n" (rsp - Smap.find i var_heights) !nbr_str
        | { expr = AUnreachable; loc } -> 
            (* On fait planter avec un code d'erreur ? *)
            failwith "Pas fait"
        | { expr = AFun (f, argl); loc } -> 
            (* On appelle la fonction puis on met le résultat dans %rsi *)
            failwith "Pas fait"
        | { expr; loc } -> 
            (* Est un calcul arithmétique *)
            failwith "Pas fait"
    in
    (* On sait que la string ne contient pas de { seul, qu'ils sont suivis de } *)
    let sl = ref (String.split_on_char '{' fs) in 
    if List.hd !sl <> "" then begin(* On veut print le début de la chaîne*)
        str_list := (List.hd !sl)::!str_list;
        incr nbr_str;
        fprintf f "\tmov $str%d, %%rdi\n\tcall my_printf\n" !nbr_str;
        sl := List.tl !sl
    end;
    let real_str_lst = List.map (String.drop_first 1) !sl in 
    List.iter2 zig_print_solo real_str_lst argl

let rec ecriture_rec f rsp var_heights = function
    | {expr = AProgram pl; loc} -> List.iter (ecriture_rec f rsp var_heights) pl 
    | {expr = AFundef (pub, s, argl, t, bloc); loc} -> 
        (* A FAIRE *)
        ecriture_rec f rsp var_heights bloc
    | {expr = ABlock pl; loc} -> List.iter (ecriture_rec f rsp var_heights) pl 
    | {expr = APrint (str, argl); loc} -> zig_print_mul f rsp var_heights str argl
    | _ -> failwith "Pas fait"

let ecriture f ast = 
    let rsp = 0 in 
    let var_heights = Smap.empty in 

    (* Création des fonctions custom *)
    (* my_printf : réaligne la pile si besoin *)
    fprintf f "my_printf: pushq %%rbp
    movq %%rsp, %%rbp
    andq $-16, %%rsp
    call printf
    movq %%rbp, %%rsp
    popq %%rbp
    ret\n";
    (* Appel de la fonction qui travaille *)
    fprintf f "main :\n";
    ecriture_rec f rsp var_heights ast;
    (* A FAIRE à la fin mettre les strings*)
    while !nbr_str >= 0 do 
        fprintf f "str%d:\t.string \"%s\"" !nbr_str (List.hd !str_list);
        decr nbr_str;
        str_list := List.tl !str_list
    done;
