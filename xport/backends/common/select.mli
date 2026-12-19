type klass =
  { cls : Gad.Class.t
  ; ctors : Gad.Function.t list
  ; methods : Gad.Function.t list
  ; accessors : Gad.Function.t list
  }

type view =
  { owner : Gad.Class.t
  ; view_ctors : Gad.Function.t list
  ; view_methods : Gad.Function.t list
  ; view_accessors : Gad.Function.t list
  }

type t =
  { functions : Gad.Function.t list
  ; classes : klass list
  ; views : view list
  ; emitted : Gad.Function.t list
  ; claims : Naming.Claims.t
  ; warnings : string list
  }

val run : Profile.t -> Naming.t -> Gad.Graph.t -> t
val base_distances : Gad.Class.t -> (Gad.Class.t * int) list
