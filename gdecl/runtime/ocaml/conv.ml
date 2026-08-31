(* Small decoders generated code composes: Value.t -> OCaml. A document is validated before it is
   decoded, so a mismatch here only happens for the one thing validation cannot know: an Int that
   does not fit OCaml's 63-bit int. *)
exception Mismatch of string

let mismatch what = raise (Mismatch what)

let int = function
  | Value.Int i ->
      if Int64.compare i (Int64.of_int max_int) > 0 || Int64.compare i (Int64.of_int min_int) < 0
      then mismatch (Printf.sprintf "integer %Ld does not fit in an OCaml int" i)
      else Int64.to_int i
  | _ -> mismatch "expected an int"

let float = function Value.Float f -> f | _ -> mismatch "expected a float"
let bool = function Value.Bool b -> b | _ -> mismatch "expected a bool"
let string = function Value.Str s -> s | _ -> mismatch "expected a string"
let bytes = function Value.Bytes s -> s | _ -> mismatch "expected bytes"
let arr = function Value.Arr l -> l | _ -> mismatch "expected a list"
let list f v = List.map f (arr v)

let option f = function
  | Value.Null -> Option.None
  | Value.Arr [ x ] -> Option.Some (f x)
  | _ -> mismatch "expected an option"
