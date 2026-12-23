open Ast

type error = { msg : string; pos : pos }

let check_call name nargs pos : error list =
  match Builtins.find name with
  | None -> [ { msg = Printf.sprintf "unknown function '%s'" name; pos } ]
  | Some b ->
      match b.arity with
      | Exact n when nargs <> n ->
          [ { msg = Printf.sprintf "function '%s' expects %d arguments, but got %d" name n nargs; pos } ]
      | AtLeast n when nargs < n ->
          [ { msg = Printf.sprintf "function '%s' expects at least %d arguments, but got %d" name n nargs; pos } ]
      | _ -> []

let rec free_vars (e : expr) : string list =
  match e.desc with
  | Num _ -> []
  | Var name -> [name]
  | Neg e1 -> free_vars e1
  | Binop (_, l, r) -> free_vars l @ free_vars r
  | Call (_, args) -> List.flatten (List.map free_vars args)

let check ?allowed_vars (e : expr) : error list =
  let rec go e acc =
    match e.desc with
    | Num _ -> acc
    | Var name -> 
        (match allowed_vars with
        | Some vars when not (List.mem name vars) ->
            { msg = Printf.sprintf "unknown variable '$%s'" name; pos = e.pos } :: acc
        | _ -> acc)
    | Neg e1 -> go e1 acc
    | Binop (_, l, r) -> go r (go l acc)
    | Call (name, args) ->
        check_call name (List.length args) e.pos @ List.fold_left (fun acc arg -> go arg acc) acc args
  in
  List.rev (go e [])