module Arity = struct
  type t =
    | Exact of int
    | AtLeast of int

  let matches t n =
    match t with
    | Exact k -> n = k
    | AtLeast k -> n >= k

  let to_string = function
    | Exact n -> Printf.sprintf "%d" n
    | AtLeast n -> Printf.sprintf "%d+" n
end

type t = {
  name : string;
  arity : Arity.t;
  impl : float list -> float;
}

let all : t list = [
  { name = "abs"; arity = Exact 1;
    impl = (function [x] -> Float.abs x | _ -> assert false);  };
  { name = "max"; arity = AtLeast 1;
    impl = (function xs -> List.fold_left Float.max neg_infinity xs) };
  { name = "min"; arity = AtLeast 1;
    impl = (function xs -> List.fold_left Float.min infinity xs) };
  { name = "pow"; arity = Exact 2;
    impl = (function [x; y] -> Float.pow x y | _ -> assert false) };
  { name = "sqrt"; arity = Exact 1;
    impl = (function [x] -> Float.sqrt x | _ -> assert false) };
  { name = "clamp"; arity = Exact 3;
    impl = (function [x; low; high] -> Float.min (Float.max x low) high | _ -> assert false) };
  {  name = "floor"; arity = Exact 1;
    impl = (function [x] -> Float.floor x | _ -> assert false) };
  { name = "ceil"; arity = Exact 1;
    impl = (function [x] -> Float.ceil x | _ -> assert false) };
  { name = "round"; arity = Exact 1;
    impl = (function [x] -> Float.round x | _ -> assert false) };
]

let find name = List.find_opt (fun b -> b.name = name) all