open Ast
open Printf

module Smap = Map.Make(String)
(* J'ai pas trouvé de meilleur nom *)
let nbr_str = ref (-1) 
let str_list = ref []

type pile = {
    rsp : int;
    var_heights : int Smap.t
}

let zig_print_mul f rsp var_heights fs argl =
    (*  var_height : Smap contenant l'emplacement des variables sur la pile depuis le début
    fs : chaîne formattée avec les {}
    argl : liste d'arguments de type program *)
    let zig_print_solo str = function 
        | { expr = AIdent i; loc } -> 
            (* On récupère la variable et la place dans %rsi *)
            str_list := ("%d"^str)::!str_list;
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
        fprintf f "\tmov $str%d, %%rdi\n\tcall my_printf\n" !nbr_str
    end;
    sl := List.tl !sl;
    let real_str_lst = List.map (String.drop_first 1) !sl in 
    List.iter2 zig_print_solo real_str_lst argl

let rec calcul_expr f = function 
    (*  Calcule une expression en utilisant les registres [%rax, %rcx, %rdx, %rsi] et place le résultat dans %rax *)
    | {expr = AInt i; loc} -> fprintf f "\tmov $%s, %%rax\n" i
    | _ -> failwith "Pas fait"

let rec ecriture_rec f p = function
    | {expr = AProgram pl; loc} -> 
        List.iter (fun fn -> let _ = ecriture_rec f p fn in ()) pl;
        p 
    | {expr = AFundef (pub, s, argl, t, bloc); loc} -> 
        (* A FAIRE *)
        let _ = ecriture_rec f p bloc in
        p
    | {expr = ABlock pl; loc} -> 
        (* Temporaire, faudra mettre des trucs pour la portée *)
        (* On se passe l'état de la pile au cours du bloc *)
        let final_p = List.fold_left (ecriture_rec f) p pl in 
        (* On doit remettre la pile en état *)
        for i = 1 to final_p.rsp - p.rsp do 
            fprintf f "\tpopq %%r11\n" (* Pour l'instant je pousse ici mais on verra *)
        done;
        p
    | {expr = ADecl (_, x, t, e); loc} ->
        (* Calculer la valeur de e *)
        calcul_expr f e;
        (* Mettre e sur la pile et noter l'emplacement dans var_heights *)
        fprintf f "\tpushq %%rax\n";
        { rsp = p.rsp + 1; var_heights = Smap.add x (p.rsp + 1) p.var_heights }
    | {expr = APrint (str, argl); loc} -> 
        zig_print_mul f p.rsp p.var_heights str argl;
        p
    | _ -> failwith "Pas fait"

let ecriture f ast = 
    let p = {rsp = 0; var_heights = Smap.empty} in 

    (* Création des fonctions *)
    fprintf f ".text\n.globl main\n\n";
    (* my_printf : réaligne la pile si besoin *)
    fprintf f "my_printf: pushq %%rbp
    movq %%rsp, %%rbp
    andq $-16, %%rsp
    call printf
    movq %%rbp, %%rsp
    popq %%rbp
    ret\n\n";
    (* Appel de la fonction qui travaille *)
    fprintf f "main:\n";
    let _ = ecriture_rec f p ast in
    (* Libérer la pile *)

    fprintf f "\tret\n\n";
    (* A la fin on met les strings*)
    fprintf f ".section .rodata\n";
    while !nbr_str >= 0 do 
        fprintf f "\tstr%d:\t.string \"%s\"\n" !nbr_str (List.hd !str_list);
        decr nbr_str;
        str_list := List.tl !str_list
    done