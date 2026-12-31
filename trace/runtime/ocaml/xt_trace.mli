type operation =
  | Size
  | Get
  | Set
  | Iterate

type record =
  | Header of
      { gad_hash : string
      ; library : string
      }
  | Call of
      { seq : int
      ; thread : int
      ; symbol : string
      }
  | Callback of
      { seq : int
      ; thread : int
      ; callee : int
      }
  | Accessor of
      { seq : int
      ; thread : int
      ; source : int
      ; operation : operation
      }
  | Done of { seq : int }
  | Failure of
      { seq : int
      ; kind : int (** [xp_error_kind] *)
      ; type_name : string
      ; message : string
      ; subject : string
      }
  | Release of { object_id : int }
  | Bool of bool
  | Int of int64
  | Uint of int64 (** the unsigned value's bits *)
  | Float of float
  | Blob of string
  | Array of
      { dtype : int (** [xp_dtype] *)
      ; shape : int array
      ; data : string
      }
  | Count of int
  | Variant of int
  | Handle of
      { object_id : int
      ; class_id : int
      }
  | Function of { callee : int }
  | View of { source : int }

(* The records of a whole trace. An error if it was never closed, as after a crash. *)
val read : string -> (record list, string) result
