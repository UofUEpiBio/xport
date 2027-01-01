type rank =
  | Exact
  | Widened
  | Checked
  | Impossible

val rank : Gad.Marshal.cell -> rank
val groups : ('a -> string) -> 'a list -> 'a list list
val formals : Gad.Function.t -> Gad.param list
val receiver_writable : Gad.Function.t -> bool
val receiver_rank : candidates:Gad.Function.t list -> Gad.Function.t -> int
val const_overload : Gad.Function.t -> Gad.Function.t -> bool
