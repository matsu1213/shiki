open Ast
open Lexer

exception Parse_error of string * pos

type tokens = (token * pos) list

let error msg pos = raise (Parse_error (msg, pos))

let rec parse_expr (toks : tokens) : expr * tokens =
  let left, rest = parse_term toks in
  parse_expr_rest left rest

and parse_expr_rest (left : expr) (toks : tokens) : expr * tokens =
  match toks with
  | (PLUS, pos) :: rest ->
      let right, rest' = parse_term rest in
      parse_expr_rest (mk pos (Binop (Add, left, right))) rest'
  | (MINUS, pos) :: rest ->
      let right, rest' = parse_term rest in
      parse_expr_rest (mk pos (Binop (Sub, left, right))) rest'
  | _ -> (left, toks)

and parse_term (toks : tokens) : expr * tokens =
  let left, rest = parse_unary toks in
  parse_term_rest left rest

and parse_term_rest (left : expr) (toks : tokens) : expr * tokens =
  match toks with
  | (STAR, pos) :: rest ->
      let right, rest' = parse_term rest in
      parse_expr_rest (mk pos (Binop (Mul, left, right))) rest'
  | (SLASH, pos) :: rest ->
      let right, rest' = parse_term rest in
      parse_expr_rest (mk pos (Binop (Div, left, right))) rest'
  | (PERCENT, pos) :: rest ->
      let right, rest' = parse_term rest in
      parse_expr_rest (mk pos (Binop (Mod, left, right))) rest'
  | _ -> (left, toks)

and parse_unary (toks : tokens) : expr * tokens =
  match toks with
  | (MINUS, pos) :: rest ->
      let e, rest' = parse_unary rest in
      (mk pos (Neg e), rest')
  | _ -> parse_primary toks

and parse_primary (toks : tokens) : expr * tokens =
  match toks with
  | (NUMBER n, pos) :: rest -> (mk pos (Num n), rest)
  | (VARIABLE name, pos) :: rest -> (mk pos (Var name), rest)
  | (IDENT name, pos) :: (LPAREN, _) :: rest ->
      let args, rest' = parse_args rest in
      (mk pos (Call (name, args)), rest')
  | (LPAREN, pos) :: rest ->
      let e, rest' = parse_expr rest in
      (match rest' with
      | (RPAREN, _) :: rest'' -> (e, rest'')
      | (tok, pos) :: _ -> error ("expected ')', but found " ^ token_to_string tok) pos
      | [] -> error "expected ')', but found end of input" pos)
  | (tok, pos) :: _ ->
      error ("unexpected token " ^ token_to_string tok) pos
  | [] -> assert false

and parse_args (toks : tokens) : expr list * tokens =
  match toks with
  | (RPAREN, _) :: rest -> ([], rest)
  | _ ->
      let first, rest = parse_expr toks in
      let rec loop acc toks =
        match toks with
        | (COMMA, _) :: rest ->
            let next, rest' = parse_expr rest in
            loop (next :: acc) rest'
        | (RPAREN, _) :: rest -> (List.rev acc, rest)
        | (tok, pos) :: _ ->
            error ("unexpected token " ^ token_to_string tok) pos
        | [] -> assert false
      in
      let args, rest' = loop [first] rest in
      (args, rest')

let parse (src : string) : expr =
  let toks = Lexer.tokenize src in
  let e, rest = parse_expr toks in
  match rest with
  | [ (EOF, _) ] -> e
  | (tok, pos) :: _ ->
      error ("unexpected token " ^ token_to_string tok) pos
  | [] -> assert false