open Gad

let julia_code = Xport_lang.Julia.name
let c_identifier = Xport_lang.C.identifier
let c_string = Xport_lang.C.string
let julia_object scope name = String.concat "_" (scope @ [ name ])
let julia_function f = julia_object (Function.scope f) (Function.name f)
let julia_class c = julia_object (Class.scope c) (Class.name c)
let julia_struct s = julia_object (Struct.scope s) (Struct.name s)

let c_function f =
  let s = Function.export_symbol f in
  let s =
    if String.length s > 3 && String.sub s 0 3 = "xp_"
    then String.sub s 3 (String.length s - 3)
    else s
  in
  "xp_jl_" ^ s
;;

let finalizer c = "xp_jl_finalize_" ^ c_identifier (julia_class c)
