(** A reference to a graph node: an id plus a lazily built body. *)

type 'a t

exception Undefined of int

val id : 'a t -> int
val force : 'a t -> 'a
val make : id:int -> (unit -> 'a) -> 'a t

val pending : id:int -> 'a t
(** A handle whose body is supplied later with {!define}. Forcing it first raises {!Undefined}. *)

val define : 'a t -> 'a -> unit
(** Supplies the body of a pending handle, once. @raise Invalid_argument if already defined. *)

val is_defined : 'a t -> bool
val equal : 'a t -> 'a t -> bool
val compare : 'a t -> 'a t -> int
val hash : 'a t -> int
