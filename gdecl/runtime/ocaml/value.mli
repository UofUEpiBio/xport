type t =
  | Int of int64
  | Float of float
  | Bool of bool
  | Str of string
  | Bytes of string
  | Null
  | Arr of t list

val equal : t -> t -> bool
val describe : t -> string
