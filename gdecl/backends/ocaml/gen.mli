(** OCaml generator: one module (a single file, returned as text) from a checked schema. *)

val generate : source:string -> Gdecl_rt.Schema.t -> string
