type part =
  { label : string
  ; var : string
  ; use : Gad.type_use
  ; is_result : bool
  }

type parent =
  | Receiver
  | Argument of int
  | Nothing

val release_var : string
val error_var : string
val has_receiver : Gad.Function.t -> bool
val is_handle : Gad.Type.t -> bool
val is_callback : Gad.Type.t -> bool
val is_unit : Gad.Type.t -> bool
val has_holder : Gad.Type.t -> bool
val indexed : Gad.Function.t -> (int * Gad.param) list
val takes_input : Gad.param -> bool
val gives_output : Gad.param -> bool
val inputs : Gad.Function.t -> (int * Gad.param) list
val input_var : int -> string
val parts : Gad.Function.t -> part list
val has_outputs : Gad.Function.t -> bool
val needs_release : Gad.Type.t -> bool
val boxed : Gad.Function.t -> bool
val parent : Gad.Function.t -> parent
val borrows_collection : Gad.type_use -> bool
val export_call : Gad.Function.t -> string

type result_kind =
  | Snapshot
  | Deferred
  | Holder
  | Assembled

type result_plan =
  { kind : result_kind
  ; callbacks : int
  ; handle : Gad.Class.t option
  ; callback_result : bool
  ; holder : bool
  }

val result_plan : snapshot:bool -> Gad.Function.t -> result_plan
