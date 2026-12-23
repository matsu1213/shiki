open Ast
open Builtins

type error = { msg : string; pos : pos }

exception Eval_error of error

let fail msg pos = raise (Eval_error { msg; pos })

(* 計算結果が nan や inf でないか確かめる *)
let finite pos v =
  if Float.is_finite v then v
  else fail "error" pos

let eval_binop op x y pos =
  match op with
  | Add -> x +. y
  | Sub -> x -. y
  | Mul -> x *. y
  | Div -> if y = 0. then fail "division by zero" pos else x /. y
  | Mod -> if y = 0. then fail "modulo by zero" pos else x -. y *. Float.floor (x /. y)

let rec eval_exn env e =
  match e.desc with
  | Num n -> n
  | Var name ->
      (match env name with
      | Some v -> v
      | None -> fail (Printf.sprintf "unknown variable '$%s'" name) e.pos)
  | Neg e1 ->
      let v1 = eval_exn env e1 in
      finite e.pos (-.v1)
  | Binop (op, l, r) -> 
    let v1 = eval_exn env l in
      let v2 = eval_exn env r in
      finite e.pos (eval_binop op v1 v2 e.pos)
  | Call (name, args) -> 
    let arg_values = List.map (eval_exn env) args in
      match Builtins.find name with
      | None -> fail (Printf.sprintf "unknown function '%s'" name) e.pos
      | Some b ->
          if not (Arity.matches b.arity (List.length arg_values)) then
            fail (Printf.sprintf "function '%s' expects %s arguments, but got %d"
                    name (Arity.to_string b.arity) (List.length arg_values)) e.pos
          else
            let result = b.impl arg_values in
            finite e.pos result

let eval ~env e : (float, error) result =
  match eval_exn env e with
  | v -> Ok v
  | exception Eval_error err -> Error err

let env_of_list pairs = fun name -> List.assoc_opt name pairs