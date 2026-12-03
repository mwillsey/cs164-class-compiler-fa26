open Ast

type value =
  | Number
  | Boolean
  | Pair of value * value
  | Function of (string * value Symtab.t)
  | Any

type environment = value Symtab.t

let string_of_value (v : value) : string =
  match v with
  | Number -> "a number"
  | Boolean -> "a boolean"
  | Pair _ -> "a pair"
  | Function _ -> "a function"
  | Any -> "anything"

let warn (exp : expr) (msg : string) : value =
  Printf.eprintf "lint: %s in %s\n%!" msg (string_of_expr exp);
  Any

let check_num exp (v : value) : unit =
  match v with Number | Any -> () | _ -> ignore (warn exp "not a number")

let join (a : value) (b : value) : value = if a = b then a else Any
let interp_prim0 = 
    function ReadNum -> Number 
    | Newline -> Boolean

let interp_prim1 exp prim v =
  match prim with
  | Add1 ->
      check_num exp v;
      Number
  | Sub1 ->
      check_num exp v;
      Number
  | Not -> Boolean
  | IsZero -> Boolean
  | IsNum -> Boolean
  | Left -> (
      match v with
      | Pair (v1, _) -> v1
      | Any -> Any
      | _ -> warn exp "expected a pair")
  | Right -> (
      match v with
      | Pair (_, v2) -> v2
      | Any -> Any
      | _ -> warn exp "expected a pair")
  | Print -> Boolean
  | IsPair | IsEmpty -> Boolean

let interp_prim2 exp prim va vb =
  match prim with
  | Plus ->
      check_num exp va;
      check_num exp vb;
      Number
  | Minus ->
      check_num exp va;
      check_num exp vb;
      Number
  | Lt ->
      check_num exp va;
      check_num exp vb;
      Boolean
  | Eq ->
      check_num exp va;
      check_num exp vb;
      Boolean
  | Pair -> Pair (va, vb)

let rec interp_exp_depth (depth : int) (defns : defn list) (env : environment)
    (exp : expr) : value =
  let interp_exp = interp_exp_depth depth in
  match exp with
  | Num _ -> Number
  | True -> Boolean
  | False -> Boolean
  | Var x when Symtab.mem x env -> Symtab.find x env
  | Var x when is_defn defns x -> Function (x, Symtab.empty)
  | Closure f -> Function (f, env)
  | Call (f, args) -> (
      let fv = interp_exp defns env f in
      match fv with
      | Function (f, closed_env) ->
          let defn = get_defn defns f in
          if List.length args = List.length defn.args then
            let vals = List.map (interp_exp defns env) args in
            let fenv =
              Symtab.add_seq
                (List.combine defn.args vals |> List.to_seq)
                closed_env
            in
            if depth >= 5 then Any
            else interp_exp_depth (depth + 1) defns fenv defn.body
          else warn exp "wrong num of args"
      | Any -> Any
      | _ -> warn exp "not a function")
  | Let (var, e, body) ->
      let e_value = interp_exp defns env e in
      interp_exp defns (Symtab.add var e_value env) body
  | If (e_cond, e_then, e_else) ->
      let _ = interp_exp defns env e_cond in
      join (interp_exp defns env e_then) (interp_exp defns env e_else)
  | Prim0 prim -> interp_prim0 prim
  | Prim1 (prim, e) ->
      let v = interp_exp defns env e in
      interp_prim1 exp prim v
  | Prim2 (prim, a, b) ->
      let va = interp_exp defns env a in
      let vb = interp_exp defns env b in
      interp_prim2 exp prim va vb
  | Do exps when List.length exps > 0 ->
      let rev_exps = List.rev_map (interp_exp defns env) exps in
      List.hd rev_exps
  | Lambda _ -> failwith "lambdas should be desugared"
  | _ -> Any

let lint (program : program) : unit =
  interp_exp_depth 0 program.defns Symtab.empty program.body |> ignore
