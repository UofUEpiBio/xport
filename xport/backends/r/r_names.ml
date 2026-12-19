open Gad

let r_code = Xport_lang.R.name
let c_identifier = Xport_lang.C.identifier
let c_string = Xport_lang.C.string
let r_object scope name = String.concat "_" (scope @ [ name ])
let r_function f = r_object (Function.scope f) (Function.name f)
let r_class c = r_object (Class.scope c) (Class.name c)
let r_struct s = r_object (Struct.scope s) (Struct.name s)
let s3_class ~library s = library ^ "." ^ r_struct s

let c_function f =
  let s = Function.export_symbol f in
  let s =
    if String.length s > 3 && String.sub s 0 3 = "xp_"
    then String.sub s 3 (String.length s - 3)
    else s
  in
  "xp_r_" ^ s
;;

let finalizer c = "xp_r_finalize_" ^ c_identifier (r_class c)
