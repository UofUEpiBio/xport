type entry =
  { path : string
  ; contents : string
  }

val write : entry list -> (string, string) result
val read : string -> (entry list, string) result
val prefix : string -> entry list -> entry list
val mux : (string * entry list) list -> (entry list, string) result
val pax_record : string -> string -> string
val select : (string * string) list -> string list -> (entry list, string) result
