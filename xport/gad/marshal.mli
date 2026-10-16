type native =
  | Int32 (** a 32-bit integer with a reserved NA value (R [integer], where [INT_MIN] is [NA]) *)
  | Float64 (** an IEEE double (R [double]) *)
  | Logical (** a boolean (R [logical]) *)

type range =
  { lo : int
  ; hi : int
  }

type cell =
  | Identity (** same representation *)
  | Widen (** lossless, no check *)
  | Check_int of range (** integer source, range test: one unsigned compare *)
  | Float_to_int of range (** double source: whole, and in range *)
  | Check_float32 (** double to [float]: a finite value must fit; NaN and infinities pass *)
  | Reject (** no such conversion *)

val integer_range : Gad_schema.dtype -> range option
val argument : native -> Gad_schema.dtype -> cell

type result_plan =
  { native : native
  ; check : range option
  }

val result : Gad_schema.dtype -> result_plan
val in_range : range -> int -> bool
val accepts : cell -> float -> bool
val c_type : Gad_schema.dtype -> string
val dtype_name : Gad_schema.dtype -> string
val all_dtypes : Gad_schema.dtype list
