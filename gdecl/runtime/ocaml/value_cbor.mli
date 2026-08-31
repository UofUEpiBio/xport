(** CBOR codec (a definite-length subset) over {!Value.t}. Output is deterministic. *)

val to_string : Value.t -> string
val of_string : string -> (Value.t, string) result
