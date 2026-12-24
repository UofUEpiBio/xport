open Gad

type kind_class =
  | Lgl
  | Int
  | Dbl
  | Str
  | Sym
  | Record
  | Tup

let class_of ty =
  match Type.kind ty with
  | Scalar dtype ->
    (match (Julia_marshal.result dtype).native with
     | Logical -> Some Lgl
     | Int32 -> Some Int
     | Float64 -> Some Dbl)
  | String -> Some Str
  | Enum _ -> Some Sym
  | Struct _ -> Some Record
  | Tuple _ -> Some Tup
  | Unit | Handle _ | Optional _ | Pointer _ | Variant _ | Array _ | Accessor _ | Callback _ -> None
;;

let class_name = function
  | Lgl -> "a Bool"
  | Int -> "an integer"
  | Dbl -> "a double"
  | Str -> "a string"
  | Sym -> "a symbol"
  | Record -> "a record"
  | Tup -> "a tuple"
;;

let profile : Xport_backend_common.Profile.t =
  { name = "Julia"
  ; preserves_aliasing = false
  ; observes_retained_writes = false
  ; null_buffers = false
  ; nested_handles = false
  ; nested_callbacks = false
  ; callback_threads = Creating_only "a Julia function can only run on the thread that created it"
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
