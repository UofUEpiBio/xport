type t =
  { op : string
  ; unary : bool
  ; member : string
  }

val of_methods : Gad.Function.t list -> t list
