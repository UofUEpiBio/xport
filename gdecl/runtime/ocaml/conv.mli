(** Decoders that generated code composes (Value.t to OCaml). *)

exception Mismatch of string

val mismatch : string -> 'a
val int : Value.t -> int
val float : Value.t -> float
val bool : Value.t -> bool
val string : Value.t -> string
val bytes : Value.t -> string
val arr : Value.t -> Value.t list
val list : (Value.t -> 'a) -> Value.t -> 'a list
val option : (Value.t -> 'a) -> Value.t -> 'a option
