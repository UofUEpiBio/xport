(* The untyped data tree every GDecl document is made of. Sexp and CBOR are two codecs over it.
   Which shape a value has (int vs ref, record vs variant) is decided by the schema, not the tree. *)
type t =
  | Int of int64
  | Float of float
  | Bool of bool
  | Str of string
  | Bytes of string
  | Null
  | Arr of t list

(* Bitwise on floats, so a NaN equals itself and codec round trips can be compared. *)
let rec equal a b =
  match (a, b) with
  | Int x, Int y -> Int64.equal x y
  | Float x, Float y -> Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
  | Bool x, Bool y -> x = y
  | Str x, Str y | Bytes x, Bytes y -> String.equal x y
  | Null, Null -> true
  | Arr x, Arr y -> List.equal equal x y
  | _ -> false

let describe = function
  | Int _ -> "int"
  | Float _ -> "float"
  | Bool _ -> "bool"
  | Str _ -> "string"
  | Bytes _ -> "bytes"
  | Null -> "null"
  | Arr l -> Printf.sprintf "list of %d" (List.length l)
