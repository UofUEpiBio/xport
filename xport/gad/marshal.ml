open Gad_schema

type native =
  | Int32
  | Float64
  | Logical

type range =
  { lo : int
  ; hi : int
  }

type cell =
  | Identity
  | Widen
  | Check_int of range
  | Float_to_int of range
  | Check_float32
  | Reject

type result_plan =
  { native : native
  ; check : range option
  }

let all_dtypes = [ Bool; I8; I16; I32; I64; U8; U16; U32; U64; F32; F64 ]
let two53 = 1 lsl 53

let integer_range = function
  | Bool | F32 | F64 -> None
  | I8 -> Some { lo = -128; hi = 127 }
  | I16 -> Some { lo = -32768; hi = 32767 }
  | I32 -> Some { lo = -(1 lsl 31); hi = (1 lsl 31) - 1 }
  | I64 -> Some { lo = -two53; hi = two53 }
  | U8 -> Some { lo = 0; hi = 255 }
  | U16 -> Some { lo = 0; hi = 65535 }
  | U32 -> Some { lo = 0; hi = (1 lsl 32) - 1 }
  | U64 -> Some { lo = 0; hi = two53 }
;;

let int32_values = { lo = -(1 lsl 31) + 1; hi = (1 lsl 31) - 1 }
let contains outer inner = outer.lo <= inner.lo && inner.hi <= outer.hi
let float32_exact = { lo = -(1 lsl 24); hi = 1 lsl 24 }

let argument native dtype =
  match native, dtype with
  | Logical, Bool -> Identity
  | Logical, _ | _, Bool -> Reject
  | Int32, I32 -> Identity
  | Int32, F64 -> Widen
  | Int32, F32 -> Check_int float32_exact
  | Int32, d ->
    (match integer_range d with
     | Some r when contains r int32_values -> Widen
     | Some r -> Check_int r
     | None -> Reject)
  | Float64, F64 -> Identity
  | Float64, F32 -> Check_float32
  | Float64, d ->
    (match integer_range d with
     | Some r -> Float_to_int r
     | None -> Reject)
;;

let result = function
  | Bool -> { native = Logical; check = None }
  | I8 | I16 | U8 | U16 -> { native = Int32; check = None }
  | I32 -> { native = Int32; check = Some int32_values }
  | U32 | F32 | F64 -> { native = Float64; check = None }
  | (I64 | U64) as d -> { native = Float64; check = integer_range d }
;;

let in_range { lo; hi } v = compare ((v - lo) lxor min_int) ((hi - lo) lxor min_int) <= 0

let accepts cell v =
  match cell with
  | Identity | Widen -> true
  | Reject -> false
  | Check_int r -> in_range r (int_of_float v)
  | Float_to_int r -> Float.is_integer v && v >= float_of_int r.lo && v <= float_of_int r.hi
  | Check_float32 -> (not (Float.is_finite v)) || Float.abs v <= Int32.float_of_bits 0x7f7fffffl
;;

let c_type = function
  | Bool -> "uint8_t"
  | I8 -> "int8_t"
  | I16 -> "int16_t"
  | I32 -> "int32_t"
  | I64 -> "int64_t"
  | U8 -> "uint8_t"
  | U16 -> "uint16_t"
  | U32 -> "uint32_t"
  | U64 -> "uint64_t"
  | F32 -> "float"
  | F64 -> "double"
;;

let dtype_name = function
  | Bool -> "bool"
  | I8 -> "i8"
  | I16 -> "i16"
  | I32 -> "i32"
  | I64 -> "i64"
  | U8 -> "u8"
  | U16 -> "u16"
  | U32 -> "u32"
  | U64 -> "u64"
  | F32 -> "f32"
  | F64 -> "f64"
;;
