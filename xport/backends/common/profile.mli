type threads =
  | Any
  | Creating_only of string

type value_class =
  { id : string
  ; description : string
  }

type t =
  { name : string
  ; preserves_aliasing : bool
  ; observes_retained_writes : bool
  ; null_buffers : bool
  ; nested_handles : bool
  ; nested_callbacks : bool
  ; callback_threads : threads
  ; value_class : Gad.Type.t -> value_class option
  }

val variant_problem : t -> Gad.Type.t list -> string option
val pointer_problem : t -> Gad.indirection -> string option
val type_problem : t -> Gad.Type.t -> string option
val function_problem : t -> Gad.Function.t -> string option
