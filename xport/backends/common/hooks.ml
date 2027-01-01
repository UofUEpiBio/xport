module C = Lang.C

type native =
  { native : Gad.Marshal.native
  ; tag : C.expr
  ; load : C.stmt
  ; is_na : C.expr
  ; is_element_na : C.expr
  ; element_type : string
  ; each : (C.expr -> C.stmt list) -> C.stmt list
    (* Runs the body for each of the [count] elements of [x], with [i] in scope, given how to load one. *)
  ; store : C.expr -> C.expr
  ; box : C.expr -> C.expr
  }

type variant_case =
  | Prefer of string list
  | Split of
      { test : C.expr
      ; yes : string
      ; no : string
      }

module type S = sig
  val kind : Gad.Type.t -> Gad.type_kind
  val supported : Gad.Type.t -> bool
  val helper : Gad.Type.t -> string
  val consumer : string
  val prefix : string
  val value_type : string
  val attrs : string list
  val verdict_type : string
  val raise_verdict : C.stmt
  val reject : string -> C.stmt
  val result_error : string -> C.stmt
  val wrong_kind : string -> C.stmt
  val penalize : C.stmt list -> C.stmt list
  val note_cost : int -> C.stmt list

  module Scalar : sig
    val natives : native list
    val discriminant : C.expr
    val single : C.stmt
    val represent : Gad.dtype -> Gad.Marshal.native * Gad.Marshal.range option
    val boolean : string
  end

  module Enum : sig
    val table_type : string
    val read : table:string -> count:int -> C.expr
    val write : table:string -> count:int -> C.expr
  end

  module Aggregate : sig
    val check_list : int -> C.stmt
    val field : string -> var:string -> C.stmt list
    val element_input : int -> C.expr
    val path_storage : C.stmt
    val field_path : string -> C.stmt
    val element_path : int -> C.stmt
    val record_begin : string list -> C.stmt list
    val record_end : Gad.Struct.t option -> C.stmt list
    val record_extras : Gad.Type.t -> Gad.Struct.t -> C.item list
    val tuple_begin : int -> C.stmt list
    val tuple_end : C.stmt list
    val set_slot : int -> C.expr -> C.stmt
    val absent : Gad.Type.t -> C.expr
    val is_absent : Gad.Type.t -> C.expr
  end

  module Variant : sig
    val tagged : Gad.Type.t list -> bool
    val cases : (string * variant_case) list
    val class_id : Gad.Type.t -> string option
    val none : C.expr
    val index_valid : C.expr -> C.expr
    val index_value : C.expr -> C.expr
    val box_index : C.expr -> C.expr
  end

  module Collection : sig
    val index_type : string
    val vector_kind : Gad.Type.t -> C.expr
    val length : kind:C.expr -> C.stmt list
    val begin_matrix : C.stmt list
    val end_matrix : C.stmt list
    val rows_to_matrix : C.stmt
    val extra_params : C.param list
    val alloc : c_type:string -> C.stmt list
    val view : Gad.dtype -> C.stmt list

    val with_item
      :  kind:C.expr
      -> index:C.expr
      -> (C.expr -> cleanup:C.stmt list -> C.stmt list)
      -> C.stmt list

    val array_result : dtype:string -> C.expr
    val accessor_result : name:string -> C.expr
    val accessor_functions : name:string -> element:string -> C.func list
    val size : accessor:bool -> dtype:string -> C.expr
    val alloc_result : kind:C.expr -> C.stmt list
    val storage : native -> C.stmt
    val dense_copy : C.stmt list
    val get : accessor:bool -> element:string -> C.stmt list
    val set_string : C.expr -> C.stmt list
    val set_item : C.expr -> C.stmt
    val finish : C.stmt list

    (* A consumer may hold a collection of records as a table, one column per field. [column] converts the
       [count] values of [x] into [into], running [cleanup] before it rejects one; [ready] runs once [count]
       is known. *)
    val table_input
      :  element:Gad.Type.t
      -> column:(Gad.Type.t -> into:C.expr -> cleanup:C.stmt list -> C.stmt list)
      -> ready:C.stmt list
      -> finish:C.stmt list
      -> C.stmt list

    (* The body of the output conversion, when such a collection is returned as a table. [scalar] checks one
       value and stores it in the consumer's representation. *)
    val table_output
      :  element:Gad.Type.t
      -> size:C.expr
      -> get:C.stmt list
      -> scalar:(Gad.dtype -> value:C.expr -> into:C.expr -> C.stmt list)
      -> C.stmt list option
  end

  module Handle : sig
    val read : C.expr -> var:string -> C.stmt list
    val retain : Gad.Class.t -> C.expr -> C.expr
    val collection_return : name:string -> Gad.Class.t -> C.func list
  end

  module Callback : sig
    val context : C.stmt list
    val args : C.expr
    val begin_arguments : int -> C.stmt list
    val push_argument : last:bool -> C.expr -> C.stmt list
    val invoke : C.stmt list
    val check_results : int -> C.stmt
    val result : C.expr
    val result_field : string -> C.expr
    val reject : arg:string -> string -> C.stmt
    val read_handle : C.expr -> label:string -> C.expr
    val retain_handle : Gad.Class.t -> C.expr -> C.expr
    val status : C.expr
    val error : C.expr
    val sink : C.expr
    val sink_context : C.expr
    val finish : C.stmt list
    val body_func : name:string -> C.stmt list -> C.func
    val trampoline : name:string -> body:string -> sink_required:bool -> C.func
    val lookup : invoke:string -> C.stmt list
    val holder_for_updates : string list -> C.stmt list
    val holder_single : C.stmt list
    val borrowed_context : int -> C.stmt list
    val received : Gad.Type.t -> C.expr
    val deliver : slot:int -> C.expr -> C.stmt
    val deliver_borrowed : Gad.Class.t -> C.stmt list
    val receive : name:string -> C.stmt list -> C.func list
    val settle : C.stmt list
    val enter_provider : C.stmt list
    val leave_provider : C.stmt list
    val invoke_func : name:string -> C.param list -> C.stmt list -> C.func
    val return_results : updates:bool -> unit_result:bool -> C.stmt list
  end

  module Shim : sig
    val name : Gad.Function.t -> string
    val label : Gad.Function.t -> string
    val formals : int list -> C.param list
    val handle_argument : int -> Gad.param -> C.stmt list
    val callback_argument : int -> Gad.param -> C.stmt list
    val array_argument : int -> Gad.param -> C.stmt list
    val before_call : Gad.Function.t -> C.stmt list
    val after_call : has_callbacks:bool -> Gad.Function.t -> C.stmt list
    val snapshot : Gad.Function.t -> bool
    val bind : Call_plan.result_plan -> Gad.Function.t -> C.stmt list
    val snapshot_result : Call_plan.result_plan -> C.stmt list
    val deferred_result : Call_plan.result_plan -> Gad.Function.t -> C.item list * C.stmt list
    val holder_result : Call_plan.result_plan -> C.stmt list
    val assembled_result : Call_plan.result_plan -> Gad.Function.t -> C.stmt list
  end
end
