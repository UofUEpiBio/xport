open Gad

let kind ty : type_kind =
  match Type.kind ty with
  | Pointer (t, { extent = One; _ }) -> Optional t
  | Pointer (t, { extent = Count n; _ }) -> Array (t, Some n)
  | Pointer (t, _) -> Array (t, None)
  | k -> k
;;

let handle_collection ty =
  match kind ty with
  | Accessor element ->
    (match kind element with
     | Handle cls -> Some cls
     | _ -> None)
  | _ -> None
;;

let rec contains_value_handles ty =
  match kind ty with
  | Handle _ -> Type.c_name ty = "xp_value_handle"
  | Optional t | Array (t, _) | Accessor t -> contains_value_handles t
  | Tuple ts | Variant ts -> List.exists contains_value_handles ts
  | Struct s ->
    List.exists (fun (field : field) -> contains_value_handles field.ty) (Struct.fields s)
  | Unit | Scalar _ | String | Enum _ | Pointer _ | Callback _ -> false
;;

let callback_inout ty =
  match Type.kind ty with
  | Pointer (value, _) when Type.c_name ty = "xp_callback_inout" -> Some value
  | _ -> None
;;
