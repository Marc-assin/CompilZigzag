open Ast
open Printf

module Smap = Map.Make(String)
let nbr_str = ref (-1) 
let str_list = ref []

type pile = { (* TODO mettre en mutable et arrêter de se le refiler en arguments*)
    rsp : int;
    var_heights : int Smap.t
}

let branch_cmt = ref 0

let rec calcul_expr f p = function 
    (*  Calcule une expression en utilisant les registres [%rax, %rcx, %rdx, %rsi] et place le résultat dans %rax *)
    | {expr = AInt i; loc; tp} -> 
        (* On bouge un entier 64 bits direct *)
        fprintf f "\tmovabsq $%s, %%rax\n" (String.replace_all ~sub:"_" ~by:"" i)
    | {expr = AIdent i; loc; tp} ->
        if i = "true" then
            fprintf f "\tmovq $1, %%rax\n";
        if i = "false" then 
            fprintf f "\tmovq $0, %%rax\n";
        if i <> "true" && i <> "false" then 
            fprintf f "\tmovq %d(%%rsp), %%rax\n" (p.rsp - Smap.find i p.var_heights);
    | {expr = ABop (op, e1, e2); loc; tp} ->
        (* Choisir la branche la plus petite comme premier argument, taille log pour les appels pile *)
        calcul_expr f p e1;
        fprintf f "\tpushq %%rax\n";
        calcul_expr f p e2;
        fprintf f "\tpopq %%rcx\n";
        begin match op with 
            | BAdd -> fprintf f "\taddq %%rcx, %%rax\n"
            | BSub -> fprintf f "\tsubq %%rcx, %%rax\n"
            | BMul -> fprintf f "\timulq %%rcx, %%rax\n"
            | BAnd -> fprintf f "\tand %%rcx, %%rax\n" 
            | BOr -> fprintf f "\tor %%rcx, %%rax\n"
            | BEq -> fprintf f "\tsubq %%rcx, %%rax\n";
                     fprintf f "\tmov $1, %%rax\n\tmovnz $0, %%rax\n"
            | BNeq -> fprintf f "\tsubq %%rcx, %%rax\n\tmovnz $1, %%rax\n"
            | BLt -> fprintf f "\tsubq %%rcx, %%rax\n";
                     let suf = (match !(e1.tp), !(e2.tp) with 
                        | Some U64_t, _ | _, Some U64_t -> "ae"
                        | _ -> "ge"
                     ) in 
                     fprintf f "\tmov $1, %%rax\n\tmov%s $0, %%rax\n" suf
            | BLeq -> fprintf f "\tsubq %%rcx, %%rax\n";
                     let suf = (match !(e1.tp), !(e2.tp) with 
                        | Some U64_t, _ | _, Some U64_t -> "a"
                        | _ -> "g"
                     ) in 
                     fprintf f "\tmov $1, %%rax\n\tmov%s $0, %%rax\n" suf
            | BGt -> fprintf f "\tsubq %%rcx, %%rax\n";
                     let suf = (match !(e1.tp), !(e2.tp) with 
                        | Some U64_t, _ | _, Some U64_t -> "be"
                        | _ -> "le"
                     ) in 
                     fprintf f "\tmov $1, %%rax\n\tmov%s $0, %%rax\n" suf
            | BGeq -> fprintf f "\tsubq %%rcx, %%rax\n";
                     let suf = (match !(e1.tp), !(e2.tp) with 
                        | Some U64_t, _ | _, Some U64_t -> "b"
                        | _ -> "l"
                     ) in 
                     fprintf f "\tmov $1, %%rax\n\tmov%s $0, %%rax\n" suf
        end
    | {expr = AUop (op, e); loc; tp} ->
        calcul_expr f p e;
        begin match op with 
            | UNeg -> fprintf f "\tsubq $0, %%rax\n"
            | UNot -> fprintf f "\txorq $1, %%rax\n"
        end
    | _ -> failwith "Pas fait c_e"

let zig_print_mul f p fs argl =
    (*  var_height : Smap contenant l'emplacement des variables sur la pile depuis le début
    fs : chaîne formattée avec les {}
    argl : liste d'arguments de type program *)
    let zig_print_solo str = function 
        | { expr = AIdent i; loc ; tp} -> 
            (* On regarde le type de la variable pour changer le %[]*)
            begin match !tp with 
                | Some U64_t -> 
                    str_list := ("%llu"^str)::!str_list;
                    fprintf f "\tmovq %d(%%rsp), %%rsi\n" (p.rsp - Smap.find i p.var_heights)
                | Some I64_t | Some Int_t -> 
                    str_list := ("%lld"^str)::!str_list;
                    fprintf f "\tmovq %d(%%rsp), %%rsi\n" (p.rsp - Smap.find i p.var_heights)
                | Some Bool_t -> 
                    (* On met la chaîne true ou false *)
                    str_list := ("%s"^str)::!str_list; 
                    fprintf f "\tmovq %d(%%rsp), %%rsi\n\taddq $0, %%rsi\n" (p.rsp - Smap.find i p.var_heights); (* Place des drapeaux *)
                    fprintf f "\tcmovz $false_str %%rsi\n"; (* On met la chaîne false *)
                    fprintf f "\tcmovnz $true_str %%rsi\n"; (* On met la chaîne true *)
                | _ -> failwith "Argument pas du bon type ???"
            end;
            incr nbr_str;
            (* On récupère la variable et la place dans %rsi *)
            fprintf f "\tmov $str%d, %%rdi\n\tcall my_printf\n" !nbr_str;
        | { expr = AUnreachable; loc } -> 
            (* On fait planter avec un code d'erreur ? *)
            failwith "Pas fait"
        | { expr = AFun (f, argl); loc } -> 
            (* On appelle la fonction puis on met le résultat dans %rsi *)
            failwith "Pas fait"
        | exp ->
            (* Est un calcul arithmétique *) 
            (* Décide du type de l'expression *)
            (* A FAIRE *)
            str_list := ("%d"^str)::!str_list;
            incr nbr_str;
            calcul_expr f p exp; (* Calcule et met dans %rax *)
            fprintf f "\tmovq %%rax, %%rsi\n\tmov $str%d, %%rdi\n\tcall my_printf\n" !nbr_str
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
        calcul_expr f p e;
        (* Mettre e sur la pile et noter l'emplacement dans var_heights *)
        fprintf f "\tpushq %%rax\n";
        { rsp = p.rsp + 1; var_heights = Smap.add x (p.rsp + 1) p.var_heights }
    | {expr = AAssign (s_o, e); loc} ->
        (* On calcule l'expression dans %rax*)
        calcul_expr f p e;
        (* On place le résultat au bon endroit de la pile *)
        (match s_o with 
            | None -> ()
            | Some s -> 
                fprintf f "\tmovq %%rax, %d(%%rsp)\n" (p.rsp - Smap.find s p.var_heights));
        p
    | {expr = APrint (str, argl); loc} -> 
        zig_print_mul f p str argl;
        p
    | _ -> failwith "Pas fait e_r"

let ecriture f ast = 
    let p = {rsp = 0; var_heights = Smap.empty} in 

    (* Création des fonctions *)
    fprintf f ".text\n.globl main\n\n";
    (* my_printf : réaligne la pile si besoin *)
    fprintf f "my_printf: 
    pushq %%rbp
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
    fprintf f "\ttrue_str:\t.string \"true\"\n";
    fprintf f "\tfalse_str:\t.string \"false\"\n";
    while !nbr_str >= 0 do 
        fprintf f "\tstr%d:\t.string \"%s\"\n" !nbr_str (List.hd !str_list);
        decr nbr_str;
        str_list := List.tl !str_list
    done