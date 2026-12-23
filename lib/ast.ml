type pos = { line : int; col : int }

type binop = Add | Sub | Mul | Div | Mod

type expr = { desc : expr_desc; pos : pos }
and expr_desc =
  | Num   of float
  | Var   of string
  | Neg   of expr
  | Binop of binop * expr * expr
  | Call  of string * expr list

let binop_to_string = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "%"

let mk pos desc = { desc; pos }

let rec to_string e =
  match e.desc with
  | Num n -> string_of_float n
  | Var name -> "$" ^ name
  | Neg e1 -> "-" ^ to_string e1
  | Binop (op, l, r) -> "(" ^ to_string l ^ " " ^ binop_to_string op ^ " " ^ to_string r ^ ")"
  | Call (name, args) -> name ^ "(" ^ String.concat ", " (List.map to_string args) ^ ")"