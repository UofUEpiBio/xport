open Gad

type t =
  { op : string
  ; unary : bool
  ; member : string
  }

let of_method f =
  let source = (Function.origin f).source_name in
  let arity = List.length (Overload.formals f) in
  if not (String.starts_with ~prefix:"operator" source)
  then None
  else (
    let op = String.sub source 8 (String.length source - 8) in
    match op, arity with
    | ("+" | "-" | "!"), 0 -> Some { op; unary = true; member = Function.name f }
    | ("+" | "-" | "*" | "/" | "%" | "==" | "!=" | "<" | "<=" | ">" | ">="), 1 ->
      Some { op; unary = false; member = Function.name f }
    | _ -> None)
;;

let of_methods methods = List.sort_uniq compare (List.filter_map of_method methods)
