open Gad.Marshal

type result_plan =
  { native : native
  ; check : range option
  }

let result = function
  | Gad.Bool -> { native = Logical; check = None }
  | I8 | I16 | U8 | U16 | I32 -> { native = Int32; check = None }
  | U32 | F32 | F64 -> { native = Float64; check = None }
  | (I64 | U64) as d -> { native = Float64; check = integer_range d }
;;
