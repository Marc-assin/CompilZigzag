open Ast
open Format
open Lexing

module Smap = Map.Make(String)

type env = typ Smap.t

exception MainNotPub of loc
exception NameError of string * loc
exception UndefinedNameError of string * loc
exception ArgtypeNotMatch of loc
exception NotAFunction of loc
exception InvalidReturnType of typ * typ * loc
exception InvalidStmtType of typ * loc
exception IncorrectArgsNumber of int * int * loc
exception IncompatibleExpressionType of typ * typ * loc
exception ConditionNotBool of typ * loc
exception IncompatibleElseType of typ * typ * loc
exception DeferNotVoid of typ * loc
exception FormatStringError of loc
exception OperandTypeError of typ * loc
exception TwoOperandTypeError of typ * typ * loc
exception IntTypeError of loc
exception NotInLoop of loc
exception ReturnInDefer of loc
exception ConstAssign of string * loc
exception UnusedName of string * loc 
exception UnassignedVar of string * loc
exception UnreachableCode of loc


let localisation pos =
    let pos = fst pos in
    let l = pos.pos_lnum in
    let c = pos.pos_cnum - pos.pos_bol + 1 in
    eprintf "Line %d, characters %d-%d:\n" l (c-1) c


let find_all p f s acc =
    let acc = ref acc in
    let n = String.length s in
    let pl = String.length p in
    for i = 0 to n-pl do
        if (String.sub s i pl) = p then
            acc := f i !acc;
    done;
    !acc

let rec eval_int = function
    | {expr = ABop (o, e1, e2); loc} ->
            begin match o with 
                | BAdd -> Int64.add (eval_int e1) (eval_int e2)
                | BMul -> Int64.mul (eval_int e1) (eval_int e2)
                | BSub -> Int64.sub (eval_int e1) (eval_int e2)
                | _ -> failwith "How did we get here"
            end
    | {expr = AUop (o, e1); loc} ->
            begin match o with 
                | UNeg -> Int64.sub 0L (eval_int e1)
                | _ -> failwith "How did we get here but unary"
            end
    | {expr = AInt i; loc} -> Int64.of_string i
    | _ -> failwith "Oh hell no"

let check_type p =
    let add_func env fnode =
        let collect_arg_types al =
            let collect_arg_type p acc = match p with
                | {expr = AParam (_, t); loc = _} -> t::acc
                | _ -> failwith "Ca devrait être un AParam dans l'AST. Suspicieux"
            in
            List.fold_right collect_arg_type al []
        in
        match fnode.expr with
        | AFundef (_, f, al, rt, _) -> if Smap.mem f env then raise (NameError (f, fnode.loc))
                                       else Smap.add f (Arrow_t (collect_arg_types al, rt)) env
        | _ -> failwith "Autre chose qu'une déclaration de fonction sous la racine de l'AST ??!?"
    in
    let base_env = Smap.of_list 
    [
        "true", Bool_t;
        "false", Bool_t;
        "divTrunc", Arrow_t ([I64_t; I64_t], I64_t);
        "rem", Arrow_t ([I64_t; I64_t], I64_t);
        "i64", Invalid_t;
        "u64", Invalid_t;
        "undefined", Undefined_t;
        "std", Invalid_t;
        "noreturn", Noreturn_t
    ]
    in 
    let init_env = function
        | {expr = AProgram (pl); loc = _} -> List.fold_left add_func base_env pl
        | _ -> failwith "La racine de l'AST n'est pas de type AProgram, étrange..."
    in
    let env = init_env p in
    let loop_cntr = ref 0 in (* Représente dans combien de boucles imbriquées on est *)
    let deferred = ref 0 in (* Représente dans combien de defer imbriqués on est *)
    let compute_types env args ert p = (* ert = expected_return_type *)
        let envs = ref [env] in
        let get_env () = List.hd !envs in
        let push_env n t = let env = List.hd !envs in envs := (Smap.add n t env)::(List.tl !envs) in
        let scope_in () = envs := (List.hd !envs)::!envs in
        let scope_out () = envs := List.tl !envs in
        let make_var = function Var_t t | t -> Var_t t in
        let clear_vart = function
            | Var_t t -> t
            | t -> t
        in
        let decl_name = ref args in (* Dictionnaire des noms déclarés mais pas encore utilisés *)
        let decl_var = ref Smap.empty in (* Dictionnaire des variables pas encore assignées *)
        let rec (<+=) t t' = match t, t' with
            | Int_t, I64_t | Int_t, U64_t | Noreturn_t, _ -> true
            | Var_t t, Var_t t' | t, Var_t t' | Var_t t, t' -> t <+= t'
            | t, t' when t = t' -> true
            | Undefined_t, t -> true 
            | _ -> false
        in
        let check_neg_u64 e =
            let n = eval_int e in 
            if (Int64.compare n 0L) < 0 then IntTypeError (e.loc) |> raise else ()
        in
        let rec compute_type = function
            | {expr = AProgram _; loc = loc} -> failwith "impossible"
            | {expr = AFundef _; loc = loc} -> failwith "impossible"
            | {expr = AIdent i; loc = loc} -> 
                if not (Smap.mem i (get_env ())) then raise (UndefinedNameError (i, loc));
                decl_name := Smap.remove i !decl_name;
                Smap.find i (get_env ())
            | {expr = AFun (name, argl); loc = loc} -> 
                begin match Smap.find_opt name (get_env ()) with 
                    | Some (Arrow_t (argtypes, rt)) -> 
                        let check_arg_type e ex_t =
                            let e_t = compute_type e in
                            if not (e_t <+= ex_t) then raise (ArgtypeNotMatch e.loc);
                            if e_t = Int_t && ex_t = U64_t then check_neg_u64 e
                        in
                        if List.length argl <> List.length argtypes then raise (IncorrectArgsNumber (List.length argtypes, List.length argl, loc));
                        List.iter2 check_arg_type argl argtypes;
                        rt
                    | Some t -> raise (NotAFunction loc)
                    | _ -> raise (UndefinedNameError (name, loc)) 
                end
            | {expr = AParam _; loc = loc} -> failwith "impossible"
            | {expr = ABlock b; loc = loc} -> 
                scope_in (); 
                let unreachable_code = ref false in
                let res = List.fold_left 
                    (fun acc e -> 
                        let t = compute_type e in 
                        if not (t <+= Void_t) then raise (InvalidStmtType (t, e.loc)); 
                        if !unreachable_code then raise (UnreachableCode (e.loc));
                        if t = Noreturn_t then unreachable_code := true;
                        t)
                    Void_t 
                    b 
                in 
                scope_out (); 
                res
            | {expr = AReturn r; loc = loc} -> 
                if !deferred > 0 then raise (ReturnInDefer loc);
                begin match r with
                    | None -> if ert = Void_t then Noreturn_t else raise (InvalidReturnType (ert, Void_t, loc))
                    | Some e -> 
                        let rt = clear_vart (compute_type e) in 
                        if not (rt <+= ert) || rt = Noreturn_t then raise (InvalidReturnType (ert, rt, loc));
                        if rt = Int_t && ert = U64_t then check_neg_u64 e;
                        Noreturn_t
                end
            | {expr = ADecl (mut, name, t, e); loc = loc} -> 
                if Smap.mem name (get_env ()) then NameError (name, loc) |> raise;
                if Smap.mem name !decl_name then raise (UnusedName (name, Smap.find name !decl_name)); 
                if Smap.mem name !decl_var then raise (UnassignedVar (name, Smap.find name !decl_var)); 
                decl_name := Smap.add name loc !decl_name;
                let e_type = compute_type e in
                if e_type = Int_t && t = U64_t then check_neg_u64 e;
                if not (e_type <+= t && e_type <> Noreturn_t) then raise (IncompatibleExpressionType (t, e_type, loc));
                push_env name (match mut.expr with 
                    | AConst -> t 
                    | AVar -> 
                        decl_var := Smap.add name loc !decl_var;
                        make_var t 
                    | _ -> failwith "Thou shan't be here");
                Void_t
            | {expr = AConst; loc = loc} -> failwith "impossible"
            | {expr = AVar; loc = loc} -> failwith "impossible"
            | {expr = AIf (cond, b1, b2_opt); loc = loc} -> let cond_t = compute_type cond in if cond_t <> Bool_t then raise (ConditionNotBool (cond_t, cond.loc)) else
                begin match b2_opt with
                    | Some b2 -> 
                        let b1_t = compute_type b1 and b2_t = compute_type b2 in 
                        if b1_t <+= b2_t && b2_t <+= Void_t then b2_t 
                        else if b2_t <+= b1_t && b1_t <+= Void_t then b1_t 
                        else raise (IncompatibleElseType (b1_t, b2_t, loc))
                    | None -> 
                        let b1_t = compute_type b1 in 
                        if not (b1_t <+= Void_t) then raise (InvalidStmtType (b1_t, b1.loc));
                        Void_t  
                end
            | {expr = AWhile (cond, b); loc = loc} -> 
                let cond_t = compute_type cond in 
                incr loop_cntr;
                if cond_t <> Bool_t then raise (ConditionNotBool (cond_t, cond.loc));
                let bt = compute_type b in 
                decr loop_cntr;
                if not (bt <+= Void_t) then raise (InvalidStmtType (bt, b.loc));
                Void_t;
            | {expr = ABreak; loc} -> 
                if !loop_cntr = 0 then raise (NotInLoop loc);
                Noreturn_t
            | {expr = AContinue; loc} -> 
                if !loop_cntr = 0 then raise (NotInLoop loc);
                Noreturn_t
            | {expr = ADefer e; loc} -> 
                incr deferred;
                let old_lc = !loop_cntr in 
                loop_cntr := 0;
                let e_t = compute_type e in
                loop_cntr := old_lc;
                decr deferred;
                if not (e_t <+= Void_t) then raise (DeferNotVoid (e_t, loc));
                e_t;
            | {expr = AAssign (name_opt, e); loc} -> 
                begin match name_opt with
                    | Some name ->
                        if not (Smap.mem name (get_env ())) then raise (UndefinedNameError (name, loc));
                        let e_t = compute_type e in
                        let ex_type = (Smap.find name (get_env ())) in
                        (match ex_type with 
                            | Var_t _ -> decl_var := Smap.remove name !decl_var;
                                decl_name := Smap.remove name !decl_name;
                            | _ -> raise (ConstAssign (name, loc)));
                        if not (e_t <+= ex_type) then raise (IncompatibleExpressionType (e_t, ex_type, loc));
                        if ex_type = U64_t && e_t = Int_t then check_neg_u64 e;
                        Void_t
                    | None -> ignore (compute_type e); Void_t
                end
            | {expr = APrint (fs, argl); loc} ->
                    let c = find_all "{}" (fun i acc -> acc+1) fs 0 in
                    let c1 = find_all "}" (fun i acc -> acc+1) fs 0 in
                    let c2 = find_all "{" (fun i acc -> acc+1) fs 0 in
                    if List.length argl <> c || c1 <> c || c2 <> c then raise (FormatStringError (loc));
                    List.iter (fun a -> match compute_type a with 
                                            | Int_t | I64_t | U64_t | Bool_t | Var_t Int_t | Var_t U64_t | Var_t I64_t | Var_t Bool_t -> ()
                                            | _ -> raise (FormatStringError (loc))
                    ) argl;
                    Void_t
            | {expr = AInt v; loc} -> Int_t
            | {expr = AUop (uop, e); loc} ->
                    begin match uop with
                        | UNeg -> let e_t = compute_type e in if e_t = I64_t || e_t = Int_t then e_t else raise (OperandTypeError (e_t, e.loc))
                        | UNot -> let e_t = compute_type e in if e_t = Bool_t then e_t else raise (OperandTypeError (e_t, e.loc))
                    end
            | {expr = ABop (bop, e1, e2); loc} ->
                    let num t1 t2 = match clear_vart t1, clear_vart t2 with
                        | Int_t, U64_t -> check_neg_u64 e1; true
                        | U64_t, Int_t -> check_neg_u64 e2; true
                        | Int_t, t -> Int_t <+= t
                        | t, Int_t -> Int_t <+= t
                        | I64_t, I64_t | U64_t, U64_t -> true
                        | _ -> false
                    in
                    let t1 = compute_type e1 and t2 = compute_type e2 in
                    begin match bop with
                        | BEq | BNeq -> if num t1 t2 || (t1 = t2 && t1 = Bool_t) then Bool_t else raise (TwoOperandTypeError (t1, t2, loc))
                        | BLt | BLeq | BGt | BGeq -> if num t1 t2 then Bool_t else raise (TwoOperandTypeError (t1, t2, loc))
                        | BAdd | BSub | BMul -> if num t1 t2 then if t1 <+= t2 then t2 else t1 else raise (TwoOperandTypeError (t1, t2, loc))
                        | BAnd| BOr -> if t1 = t2 && t1 = Bool_t then Bool_t else raise (TwoOperandTypeError (t1, t2, loc))
                    end
            | {expr = AUnreachable; loc} -> Noreturn_t
        in
        let bt = compute_type p in
        if ert = Void_t || bt = Noreturn_t then ()
        else raise (InvalidReturnType (ert, bt, p.loc));
        if not (Smap.is_empty !decl_name) then Smap.iter (fun i v -> raise (UnusedName (i, v))) !decl_name;
        if not (Smap.is_empty !decl_var) then Smap.iter (fun i v -> raise (UnassignedVar (i, v))) !decl_var;
    in
    let check_func = function
        | {expr = AFundef (pub, fname, argl, rt, b); loc} ->
            if (not pub) && fname = "main" then MainNotPub loc |> raise;
            let args = ref Smap.empty in
            let collect_arg env = function
                | {expr = AParam (Some x, t); loc = loc} -> 
                    if Smap.mem x env then raise (NameError (x, loc));
                    args := Smap.add x loc !args;
                    Smap.add x t env
                | {expr = AParam (None, t); loc = loc} -> env
                | _ -> failwith "It's a trap!"
            in
            let env = List.fold_left collect_arg env argl in 
            compute_types env !args rt b;
        | _ -> failwith "Faut se ressaisir"
    in match p.expr with 
        | AProgram p -> List.iter check_func p
        | _ -> failwith "Something in here smells foul"



