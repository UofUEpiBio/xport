module M = Gad.Marshal
module Kinds = Xport_backend_common.Kinds
open R_names
open R_profile
open Gad

let rec helper ty =
  match Kinds.kind ty with
  | Scalar d -> M.dtype_name d
  | String -> "str"
  | Enum e -> "enum_" ^ c_identifier (r_object (Enum.scope e) (Enum.name e))
  | Optional t when Kinds.callback_inout ty <> None -> "inout_" ^ helper t
  | Struct _ | Optional _ | Variant _ | Tuple _ -> c_identifier (Type.c_name ty)
  | Array (t, extent) ->
    "array_"
    ^ helper t
    ^
      (match extent with
      | None -> "_dynamic"
      | Some n -> "_fixed" ^ string_of_int n)
  | Accessor t ->
    (match Kinds.kind t with
     | Handle c -> "handle_accessor_" ^ c_identifier (r_class c)
     | _ -> "accessor_" ^ helper t)
  | Callback (ret, args) ->
    let result =
      match Kinds.kind ret with
      | Unit -> "void"
      | _ -> helper ret
    in
    String.concat "_" ("callback" :: result :: List.map helper args)
  | Handle cls when Type.c_name ty = "xp_callback_handle" ->
    "callback_handle_" ^ c_identifier (r_class cls)
  | Handle cls when Type.c_name ty = "xp_callback_borrowed" ->
    "callback_borrowed_" ^ c_identifier (r_class cls)
  | Handle cls when Type.c_name ty = "xp_value_handle" ->
    "value_handle_" ^ c_identifier (r_class cls)
  | Unit | Handle _ -> invalid_arg "R_types.helper: not a value type"
  | Pointer _ -> invalid_arg "R_types.helper: a pointer is viewed through R_kind"
;;

let arg_call ty x fn label = [%string "xp_r_arg_%{helper ty}(%{x}, %{fn}, %{label})"]
let ret_call ty v fn = [%string "xp_r_ret_%{helper ty}(%{v}, %{fn})"]

let na_capable ty =
  match Kinds.kind ty with
  | Scalar _ | String | Enum _ -> true
  | _ -> false
;;

let na_value ty =
  match Kinds.kind ty with
  | Scalar d ->
    (match (R_marshal.result d).native with
     | M.Logical -> "Rf_ScalarLogical(NA_LOGICAL)"
     | Int32 -> "Rf_ScalarInteger(NA_INTEGER)"
     | Float64 -> "Rf_ScalarReal(NA_REAL)")
  | String | Enum _ -> "Rf_ScalarString(NA_STRING)"
  | _ -> "R_NilValue"
;;

let struct_constructor ty = "xp_r_new_" ^ helper ty
let callback_trampoline ty = "xp_r_trampoline_" ^ helper ty
let callback_invoke ty = "xp_r_invoke_" ^ helper ty
let callback_tag ty = [%string "Rf_install(%{c_string (callback_invoke ty)})"]

let plain_handle ty =
  match Kinds.kind ty with
  | Handle cls when Type.c_name ty = "xp_handle" -> Some cls
  | _ -> None
;;

let scorable ty =
  type_problem ty = None
  && Kinds.callback_inout ty = None
  &&
  match Kinds.kind ty with
  | Scalar _ | String | Enum _ | Struct _ | Tuple _ | Optional _ | Variant _ | Array _ | Accessor _
    -> true
  | Handle _ -> Type.c_name ty = "xp_value_handle"
  | Unit | Callback _ | Pointer _ -> false
;;

let score_routine ty =
  match plain_handle ty with
  | Some cls -> Some ("xp_r_score_handle_" ^ c_identifier (r_class cls))
  | None -> if scorable ty then Some ("xp_r_score_" ^ helper ty) else None
;;

let score_routines types = List.sort_uniq compare (List.filter_map score_routine types)
