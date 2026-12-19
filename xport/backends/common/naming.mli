type t =
  { flatten : string list -> string -> string
  ; reserved_members : string list
  ; reserved_by : string
  }

val qualified : string list -> string -> string
val function_label : Gad.Function.t -> string
val member_problem : t -> taken:string list -> Gad.Function.t -> string option

module Claims : sig
  type t

  val create : unit -> t
  val claim : t -> string -> bool
end
