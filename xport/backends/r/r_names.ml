open Gad

let reserved =
  [ "if"
  ; "else"
  ; "repeat"
  ; "while"
  ; "function"
  ; "for"
  ; "next"
  ; "break"
  ; "TRUE"
  ; "FALSE"
  ; "NULL"
  ; "Inf"
  ; "NaN"
  ; "NA"
  ; "in"
  ]
;;

let syntactic s =
  s <> ""
  && (not (List.mem s reserved))
  && (match s.[0] with
      | 'a' .. 'z' | 'A' .. 'Z' | '.' -> true
      | _ -> false)
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' -> true
         | _ -> false)
       s
;;

let r_code s =
  if syntactic s
  then s
  else "`" ^ String.concat "\\`" (String.split_on_char '`' (String.escaped s)) ^ "`"
;;

let c_identifier s =
  String.map
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c
      | _ -> '_')
    s
;;

let c_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | c when Char.code c < 32 || Char.code c = 127 ->
        Buffer.add_string b (Printf.sprintf "\\%03o" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b
;;

let r_string s = "\"" ^ String.concat "\\\"" (String.split_on_char '"' (String.escaped s)) ^ "\""
let qualified scope name = String.concat "::" (scope @ [ name ])
let function_label f = qualified (Function.scope f) (Function.name f)
let r_object scope name = String.concat "_" (scope @ [ name ])
let r_function f = r_object (Function.scope f) (Function.name f)
let r_class c = r_object (Class.scope c) (Class.name c)
let r_struct s = r_object (Struct.scope s) (Struct.name s)
let s3_class ~library s = library ^ "." ^ r_struct s

let c_function f =
  let s = Function.shim_symbol f in
  let s =
    if String.length s > 3 && String.sub s 0 3 = "xp_"
    then String.sub s 3 (String.length s - 3)
    else s
  in
  "xp_r_" ^ s
;;

let finalizer c = "xp_r_finalize_" ^ c_identifier (r_class c)
let enum_table e = "xp_r_enum_" ^ c_identifier (r_object (Enum.scope e) (Enum.name e))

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
    (match (Gad.Marshal.result dtype).native with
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

let variant_problem alternatives =
  let classes = List.map (fun t -> t, class_of t) alternatives in
  match List.find_opt (fun (_, c) -> c = None) classes with
  | Some (t, _) ->
    Some
      (Printf.sprintf "a variant alternative of kind %s cannot be told apart in R" (Type.display t))
  | None ->
    let rec clash = function
      | [] -> None
      | (t, Some c) :: rest ->
        (match List.find_opt (fun (_, c') -> c' = Some c) rest with
         | Some (t', _) ->
           Some
             (Printf.sprintf
                "variant alternatives %s and %s are both %s in R, so a value cannot choose"
                (Type.display t)
                (Type.display t')
                (class_name c))
         | None -> clash rest)
      | (_, None) :: rest -> clash rest
    in
    clash classes
;;

let pointer_problem (i : indirection) =
  if i.aliasing = Identity
  then
    Some
      "R cannot preserve pointer aliasing: a write through one pointer would have to be visible \
       through the others"
  else if i.writable && i.lifetime <> Call
  then Some "R cannot observe a provider's later writes to retained storage"
  else if i.nullable && i.extent <> One
  then Some "a buffer is storage and cannot be null in R"
  else None
;;

let rec type_problem ?(nested = false) ty =
  match Type.kind ty with
  | Pointer (t, i) ->
    (match pointer_problem i with
     | Some p -> Some p
     | None -> type_problem ~nested:true t)
  | Handle _ when nested && Type.c_name ty <> "xp_value_handle" ->
    Some "a handle must be a direct parameter or result"
  | Unit | Scalar _ | String | Enum _ | Handle _ -> None
  | Callback _ when nested -> Some "a callback must be a direct parameter or result"
  | Callback (ret, args) ->
    List.find_map
      (fun t ->
         match Type.kind t with
         | Handle _ when List.mem (Type.c_name t) [ "xp_callback_handle"; "xp_callback_borrowed" ]
           -> None
         | Handle _ -> Some "a callback handle needs a callback lifetime descriptor"
         | _ -> type_problem ~nested:true t)
      (ret :: args)
  | Struct s ->
    List.find_map (fun (f : Gad.field) -> type_problem ~nested:true f.ty) (Struct.fields s)
  | Accessor _ when R_kind.handle_collection ty <> None ->
    if nested then Some "a collection of handles must be a direct parameter or result" else None
  | Optional t | Array (t, _) | Accessor t -> type_problem ~nested:true t
  | Tuple ts -> List.find_map (type_problem ~nested:true) ts
  | Variant ts -> List.find_map (type_problem ~nested:true) ts
;;

let bridge_problem (p : param) =
  match Type.kind p.ty.ty, p.ty.invocation with
  | Callback _, Some { context = AnyThread; why } ->
    let source =
      match why.by with
      | Inferred -> "inferred"
      | Inline -> "annotation"
      | Config -> "config"
    in
    Some
      (Printf.sprintf
         "parameter '%s': the provider may call it from another thread (stated by %s), but an R \
          function can only run on the thread that created it"
         p.name
         source)
  | _ -> None
;;

let function_problem f =
  let uses = Function.ret f :: List.map (fun (p : param) -> p.ty) (Function.params f) in
  let params = Function.params f in
  let callback_output (p : param) =
    p.dir <> In
    &&
    match Type.kind p.ty.ty with
    | Callback _ -> true
    | _ -> false
  in
  if List.exists callback_output params
  then Some "callback parameters must be inputs"
  else (
    match List.find_map bridge_problem params with
    | Some problem -> Some problem
    | None ->
      (match List.find_map (fun (u : type_use) -> type_problem u.ty) uses with
       | Some p -> Some p
       | None ->
         let names = List.map (fun (p : param) -> p.name) params in
         if List.length (List.sort_uniq compare names) <> List.length names
         then Some "two parameters have the same name"
         else None))
;;
