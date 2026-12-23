open Shiki.Lexer
open Shiki.Ast
open Shiki.Parser

let run ?(vars = []) src =
  try
    let e = Shiki.Parser.parse src in
    match Shiki.Check.check ~allowed_vars:(List.map fst vars) e with
    | _ :: _ as errors ->
        List.iter
          (fun (err : Shiki.Check.error) ->
            Printf.printf "%d列目: %s\n" err.pos.col err.msg)
          errors
    | [] -> (
        match Shiki.Eval.eval ~env:(Shiki.Eval.env_of_list vars) e with
        | Ok v -> Printf.printf "%s = %g\n" src v
        | Error err -> Printf.printf "%d列目: %s\n" err.pos.col err.msg)
  with
  | Shiki.Lexer.Lexing_error (msg, pos)
  | Shiki.Parser.Parse_error (msg, pos) ->
      Printf.printf "%d列目: %s\n" pos.col msg

let () =
  run ~vars:[ ("value", 5.) ] "$value * 10 + 1";
  run ~vars:[ ("value", 150.) ] "clamp($value, 1, 100)"