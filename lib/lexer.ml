open Ast

type token =
  | NUMBER of float | VARIABLE of string | IDENT of string
  | PLUS | MINUS | STAR | SLASH | PERCENT
  | LPAREN | RPAREN | COMMA | EOF

exception Lexing_error of string * pos

let is_digit c = '0' <= c && c <= '9'
let is_alpha c = ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || c = '_'
let is_ident_char c = is_alpha c || is_digit c

let rec scan_while pred src i = 
  if i < String.length src && pred src.[i]
    then scan_while pred src (i + 1)
    else i

let tokenize (src : string) : (token * pos) list =
  let len = String.length src in
  let rec loop i line line_start acc =
    let pos = { line; col = i - line_start + 1 } in
    if i >= len then List.rev ((EOF, pos) :: acc)
    else
      match src.[i] with
      | ' ' | '\t' | '\r' -> loop (i + 1) line line_start acc
      | '\n' -> loop (i + 1) (line + 1) (i + 1) acc
      | '+' -> loop (i + 1) line line_start ((PLUS, pos) :: acc)
      | '-' -> loop (i + 1) line line_start ((MINUS, pos) :: acc)
      | '*' -> loop (i + 1) line line_start ((STAR, pos) :: acc)
      | '/' -> loop (i + 1) line line_start ((SLASH, pos) :: acc)
      | '%' -> loop (i + 1) line line_start ((PERCENT, pos) :: acc)
      | '(' -> loop (i + 1) line line_start ((LPAREN, pos) :: acc)
      | ')' -> loop (i + 1) line line_start ((RPAREN, pos) :: acc)
      | ',' -> loop (i + 1) line line_start ((COMMA, pos) :: acc)
      | c when is_digit c -> 
        let j = scan_while (fun c -> is_digit c || c = '.') src i in
        let num_str = String.sub src i (j - i) in
        let num = float_of_string num_str in
        loop j line line_start ((NUMBER num, pos) :: acc)
      | c when is_alpha c -> 
        let j = scan_while is_ident_char src i in
        let ident_str = String.sub src i (j - i) in
        loop j line line_start ((IDENT ident_str, pos) :: acc)
      | '$' -> 
        if i + 1 < len && is_alpha src.[i + 1] then
          let j = scan_while is_ident_char src (i + 1) in
          let var_str = String.sub src (i + 1) (j - i - 1) in
          loop j line line_start ((VARIABLE var_str, pos) :: acc)
        else
          raise (Lexing_error ("invalid variable name", pos))
      | c -> raise (Lexing_error (Printf.sprintf "unexpected character '%c'" c, pos))
  in
  loop 0 1 0 []

let token_to_string = function
  | NUMBER n -> string_of_float n
  | VARIABLE name -> "$" ^ name
  | IDENT name -> name
  | PLUS -> "+"
  | MINUS -> "-"
  | STAR -> "*"
  | SLASH -> "/"
  | PERCENT -> "%"
  | LPAREN -> "("
  | RPAREN -> ")"
  | COMMA -> ","
  | EOF -> "<EOF>"