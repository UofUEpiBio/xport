open Gad_schema

let numeric_dtype = function
  | Scalar (Bool | F32 | F64) -> false
  | Scalar _ -> true
  | _ -> false
;;

let is_float = function
  | Scalar (F32 | F64) -> true
  | _ -> false
;;

let unsigned value =
  if
    value <> ""
    && String.for_all
         (function
           | '0' .. '9' -> true
           | _ -> false)
         value
  then Int64.of_string_opt ("0u" ^ value)
  else None
;;

let unsigned_literal value = Option.map (Printf.sprintf "%LuULL") (unsigned value)

let signed_literal value =
  Int64.of_string_opt value
  |> Option.map (fun n ->
    if n = Int64.min_int then "(-9223372036854775807LL - 1)" else Printf.sprintf "(%LdLL)" n)
;;

let real_literal value =
  match float_of_string_opt value with
  | Some n when Float.is_finite n ->
    let text = Printf.sprintf "%.17g" n in
    Some (if String.contains text '.' || String.contains text 'e' then text else text ^ ".0")
  | _ -> None
;;

let literal kind value =
  match kind with
  | Scalar (U8 | U16 | U32 | U64) -> unsigned_literal value
  | Scalar (F32 | F64) -> real_literal value
  | Scalar Bool -> if value = "0" || value = "1" then Some value else None
  | Scalar _ | Enum _ -> signed_literal value
  | _ -> None
;;

let is_sized = function
  | String | Array _ | Accessor _ -> true
  | _ -> false
;;

let compatible kind (test : constraint_) =
  match test with
  | Min n | Max n -> (numeric_dtype kind || is_float kind) && Option.is_some (literal kind n)
  | OneOf values ->
    values <> []
    &&
      (match kind with
      | String -> true
      | Enum e ->
        List.for_all
          (fun value ->
             List.exists
               (fun (entry : enumerator) -> value = string_of_int entry.value)
               (Enum.enumerators e))
          values
      | _ -> List.for_all (fun n -> Option.is_some (literal kind n)) values)
  | NonEmpty -> is_sized kind
  | Length (low, high) ->
    is_sized kind
    &&
      (match unsigned low, unsigned high with
      | Some lo, Some hi -> Int64.unsigned_compare lo hi <= 0
      | _ -> false)
  | Finite -> is_float kind
  | NonNull ->
    (match kind with
     | Optional _ | Callback _ -> true
     | _ -> false)
;;
