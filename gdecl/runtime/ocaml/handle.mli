type 'a t

exception Undefined of int

val id : 'a t -> int
val force : 'a t -> 'a
val make : id:int -> (unit -> 'a) -> 'a t
val pending : id:int -> 'a t
val define : 'a t -> 'a -> unit
val is_defined : 'a t -> bool
val equal : 'a t -> 'a t -> bool
val compare : 'a t -> 'a t -> int
val hash : 'a t -> int
