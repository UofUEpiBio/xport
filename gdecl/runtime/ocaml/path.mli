type t

val root : string -> t
val field : string -> t -> t
val index : int -> t -> t
val render : t -> string
