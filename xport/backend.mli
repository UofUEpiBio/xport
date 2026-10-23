type t =
  { name : string
  ; dir : string
  ; runtime : string list (** the runtime files its output includes *)
  ; generate : Gad.Graph.t -> (Tar.entry list * string list, string) result
  }

val all : t list
val find : ?r_options:Xport_backend_r.options -> string -> t option
