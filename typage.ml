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
    in (* TODO ajouter les trucs qui manquent *)
    let init_env = function
        | {expr = AProgram (pl); loc = _} -> List.fold_left add_func base_env pl
        | _ -> failwith "La racine de l'AST n'est pas de type AProgram, étrange..."
    in
    let env = init_env p in
    let compute_types env ert p = (* ert = expected_return_type *)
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
        let rec (<+=) t t' = match t, t' with
            | Int_t, I64_t | Int_t, U64_t | Noreturn_t, _ -> true
            | Var_t t, Var_t t' | t, Var_t t' | Var_t t, t' -> t <+= t'
            | t, t' when t = t' -> true
            | Undefined_t, t -> true (* TODO vérifier que f(undefined) type correctement *)
            | _ -> false
        in
        let rec compute_type = function
            | {expr = AProgram _; loc = loc} -> failwith "impossible"
            | {expr = AFundef _; loc = loc} -> failwith "impossible"
            | {expr = AIdent i; loc = loc}-> if Smap.mem i (get_env ()) then Smap.find i (get_env ()) else raise (UndefinedNameError (i, loc))
            | {expr = AFun (name, argl); loc = loc} -> begin match Smap.find_opt name (get_env ()) with 
                                    | Some (Arrow_t (argtypes, rt)) -> 
                                            let check_arg_type aname atype = if compute_type aname <+= atype then () else raise (ArgtypeNotMatch aname.loc) in
                                            if List.length argl <> List.length argtypes then raise (IncorrectArgsNumber (List.length argtypes, List.length argl, loc));
                                            List.iter2 check_arg_type argl argtypes;
                                            rt
                                    | Some t -> raise (NotAFunction loc)
                                    | _ -> raise (UndefinedNameError (name, loc)) end
            | {expr = AParam _; loc = loc} -> failwith "impossible"
            | {expr = ABlock b; loc = loc} -> scope_in (); let res = List.fold_left (fun acc e -> let t = compute_type e in if not (t <+= Void_t) then raise (InvalidStmtType (t, loc)); t) Void_t b in scope_out (); res
            | {expr = AReturn r; loc = loc} -> begin match r with
                            | None -> if ert = Void_t then Noreturn_t else raise (InvalidReturnType (ert, Void_t, loc))
                            | Some e -> let rt = clear_vart (compute_type e) in if rt <+= ert then Noreturn_t else raise (InvalidReturnType (ert, rt, loc)) end
            | {expr = ADecl (mut, name, t, e); loc = loc} -> 
                if Smap.mem name (get_env ()) then NameError (name, loc) |> raise;
                begin match mut with
                    | {expr = AConst; loc = loc'} -> let e_type = compute_type e in
                        (if e_type = Int_t && t = U64_t then 
                            let n = eval_int e in 
                            (if (Int64.compare n 0L) < 0 then IntTypeError (e.loc) |> raise));
                        if e_type <+= t && e_type <> Noreturn_t then push_env name t else raise (IncompatibleExpressionType (t, e_type, loc));
                        Void_t
                    | {expr = AVar; loc = loc'} -> let e_type = compute_type e in 
                        (if e_type = Int_t && t = U64_t then 
                            let n = eval_int e in 
                            (if (Int64.compare n 0L) < 0 then IntTypeError (e.loc) |> raise));
                        if e_type <+= t && e_type <> Noreturn_t then push_env name (make_var t) else raise (IncompatibleExpressionType (t, e_type, loc));
                        Void_t
                    | _ -> failwith "Thou shan't be here"
                        (*TODO check que la variable est utilisée*)
                end
            | {expr = AConst; loc = loc} -> failwith "impossible"
            | {expr = AVar; loc = loc} -> failwith "impossible"
            | {expr = AIf (cond, b1, b2_opt); loc = loc} -> let cond_t = compute_type cond in if cond_t <> Bool_t then raise (ConditionNotBool (cond_t, cond.loc)) else
                begin match b2_opt with
                    | Some b2 -> let b1_t = compute_type b1 and b2_t = compute_type b2 in if b1_t <+= b2_t && b2_t <+= Void_t then b2_t else if b2_t <+= b1_t && b1_t <+= Void_t then b1_t else raise (IncompatibleElseType (b1_t, b2_t, loc))
                    | None -> compute_type b1
                end
            | {expr = AWhile (cond, b); loc = loc} -> let cond_t = compute_type cond in if cond_t <> Bool_t then raise (ConditionNotBool (cond_t, cond.loc))
                                                      else compute_type b
            | {expr = ABreak; loc} -> Noreturn_t
            | {expr = AContinue; loc} -> Noreturn_t
            | {expr = ADefer e; loc} -> let e_t = compute_type e in if e_t <+= Void_t then e_t else raise (DeferNotVoid (e_t, loc))
            | {expr = AAssign (name_opt, e); loc} -> 
                begin match name_opt with
                    | Some name ->
                            if Smap.mem name (get_env ()) then
                                let e_t = compute_type e in
                                let e_type = (Smap.find name (get_env ())) in
                                if e_t <+= e_type then begin
                                    (if e_type = U64_t && e_t = Int_t then
                                        let n = eval_int e in
                                        (if (Int64.compare n Int64.zero) < 0 then
                                            IntTypeError (e.loc) |> raise));
                                    Void_t
                                end
                                else raise (IncompatibleExpressionType (e_t, e_type, loc))
                            else raise (UndefinedNameError (name, loc))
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
                        | Int_t, U64_t -> let n = eval_int e1 in if (Int64.compare n 0L) < 0 then IntTypeError (e1.loc) |> raise else true
                        | U64_t, Int_t -> let n = eval_int e2 in if (Int64.compare n 0L) < 0 then IntTypeError (e2.loc) |> raise else true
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
        else raise (InvalidReturnType (ert, bt, p.loc))
    in
    let check_func = function
        | {expr = AFundef (pub, fname, argl, rt, b); loc = loc} ->
            if (not pub) && fname = "main" then MainNotPub loc |> raise;
            let collect_arg env = function
                | {expr = AParam (Some x, t); loc = loc} -> if Smap.mem x env then raise (NameError (x, loc))
                                                            else Smap.add x t env
                | {expr = AParam (None, t); loc = loc} -> env
                | _ -> failwith "It's a trap!"
            in
            let env = List.fold_left collect_arg env argl in compute_types env rt b;
        | _ -> failwith "Faut se ressaisir"
    in match p.expr with 
        | AProgram p -> List.iter check_func p
        | _ -> failwith "Something in here smells foul"



