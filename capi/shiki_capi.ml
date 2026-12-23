open Shiki

(* コンパイル済みの式を保管する表 *)
let table : (int, Ast.expr) Hashtbl.t = Hashtbl.create 16
let next_id = ref 0
let last_error = ref ""

let set_error msg (pos : Ast.pos) =
  last_error := Printf.sprintf "%d:%d: %s" pos.line pos.col msg

let compile (src : string) : int =
  try
    let e = Parser.parse src in
    match Check.check e with
    | [] ->
        let id = !next_id in
        incr next_id;
        Hashtbl.replace table id e;
        id
    | errors ->
      List.iter
          (fun (err : Check.error) ->
            Printf.printf "%d列目: %s\n" err.pos.col err.msg)
          errors;
        -1
  with
  | Lexer.Lexing_error (msg, pos) | Parser.Parse_error (msg, pos) ->
      set_error msg pos;
      -1
  | exn ->
      last_error := Printexc.to_string exn;
      -1

let eval (h : int) (names : string array) (values : float array) : float =
  match Hashtbl.find_opt table h with
  | None ->
      (* 不正なハンドルのエラー *)
      Float.nan
  | Some e ->
      (* names から name を探し、同じ位置の values を返す *)
      let env name = match Array.find_index (fun n -> n = name) names with
        | Some i -> Some values.(i)
        | None -> None
      in
      (match Eval.eval ~env e with
       | Ok v -> v
       | Error err ->
           set_error err.msg err.pos;
           Float.nan)

let free (h : int) : unit = Hashtbl.remove table h

let get_last_error () : string = !last_error

(* C から名前で呼び出せるように登録する *)
let () =
  Callback.register "shiki_compile" compile;
  Callback.register "shiki_eval" eval;
  Callback.register "shiki_free" free;
  Callback.register "shiki_last_error" get_last_error