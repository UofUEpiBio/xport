open Gad.Marshal

type result_plan =
  { native : native
  ; check : range option
  }

let int32_values = { lo = -(1 lsl 31) + 1; hi = (1 lsl 31) - 1 }

let result = function
  | Gad.Bool -> { native = Logical; check = None }
  | I8 | I16 | U8 | U16 -> { native = Int32; check = None }
  | I32 -> { native = Int32; check = Some int32_values }
  | U32 | F32 | F64 -> { native = Float64; check = None }
  | (I64 | U64) as d -> { native = Float64; check = integer_range d }
;;
