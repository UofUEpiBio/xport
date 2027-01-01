open Gad

type kind_class =
  | Lgl
  | Int
  | Dbl
  | Chr
  | List_struct
  | List_tuple

let class_of ty =
  match Type.kind ty with
  | Scalar dtype ->
    (match (R_marshal.result dtype).native with
     | Logical -> Some Lgl
     | Int32 -> Some Int
     | Float64 -> Some Dbl)
  | String | Enum _ -> Some Chr
  | Struct _ -> Some List_struct
  | Tuple _ -> Some List_tuple
  | Unit | Handle _ | Optional _ | Pointer _ | Variant _ | Array _ | Accessor _ | Callback _ -> None
;;

let class_name = function
  | Lgl -> "a logical"
  | Int -> "an integer"
  | Dbl -> "a double"
  | Chr -> "a string"
  | List_struct -> "a struct"
  | List_tuple -> "a tuple"
;;

let profile : Xport_backend_common.Profile.t =
  { name = "R"
  ; preserves_aliasing = false
  ; observes_retained_writes = false
  ; null_buffers = false
  ; nested_handles = false
  ; nested_callbacks = false
  ; callback_threads = Creating_only "an R function can only run on the thread that created it"
  ; value_class =
      (fun ty ->
        Option.map
          (fun c -> { Xport_backend_common.Profile.id = class_name c; description = class_name c })
          (class_of ty))
  }
;;

let type_problem = Xport_backend_common.Profile.type_problem profile
let variant_problem = Xport_backend_common.Profile.variant_problem profile
let function_problem = Xport_backend_common.Profile.function_problem profile
