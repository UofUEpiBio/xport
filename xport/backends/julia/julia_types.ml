module M = Gad.Marshal
module Kinds = Xport_backend_common.Kinds
open Julia_names
open Julia_profile
open Gad

let rec helper ty =
  match Kinds.kind ty with
  | Scalar d -> M.dtype_name d
  | String -> "str"
  | Enum e -> "enum_" ^ c_identifier (julia_object (Enum.scope e) (Enum.name e))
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
     | Handle c -> "handle_accessor_" ^ c_identifier (julia_class c)
     | _ -> "accessor_" ^ helper t)
  | Callback (ret, args) ->
    let result =
      match Kinds.kind ret with
      | Unit -> "void"
      | _ -> helper ret
    in
    String.concat "_" ("callback" :: result :: List.map helper args)
  | Handle cls when Type.c_name ty = "xp_callback_handle" ->
    "callback_handle_" ^ c_identifier (julia_class cls)
  | Handle cls when Type.c_name ty = "xp_callback_borrowed" ->
    "callback_borrowed_" ^ c_identifier (julia_class cls)
  | Handle cls when Type.c_name ty = "xp_value_handle" ->
    "value_handle_" ^ c_identifier (julia_class cls)
  | Unit | Handle _ -> invalid_arg "Julia_types.helper: not a value type"
  | Pointer _ -> invalid_arg "Julia_types.helper: a pointer is viewed through its target"
;;

let arg_call ty x fn label = [%string "xp_jl_arg_%{helper ty}(%{x}, %{fn}, %{label})"]
let ret_call ty v fn = [%string "xp_jl_ret_%{helper ty}(%{v}, %{fn})"]
let callback_trampoline ty = "xp_jl_trampoline_" ^ helper ty
let callback_invoke ty = "xp_jl_invoke_" ^ helper ty
let callback_tag ty = c_string (callback_invoke ty)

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
  | Some cls -> Some ("xp_jl_score_handle_" ^ c_identifier (julia_class cls))
  | None -> if scorable ty then Some ("xp_jl_score_" ^ helper ty) else None
;;

let score_routines types = List.sort_uniq compare (List.filter_map score_routine types)
