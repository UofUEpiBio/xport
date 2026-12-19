open Gad

let qualified scope name = String.concat "::" (scope @ [ name ])
let function_name f = qualified (Function.scope f) (Function.name f)

let decider = function
  | Inferred -> "inferred"
  | Inline -> "inline"
  | Config -> "config"
;;

let extent_text = function
  | One -> "one value"
  | Count n -> Printf.sprintf "%d elements" n
  | FromParam n -> Printf.sprintf "elements counted by parameter %d" n
  | NulTerminated -> "up to the first zero"
;;

let indirection_text (i : indirection) =
  Printf.sprintf
    "%s, %s, %s, lifetime %s, aliasing %s (%s: %s)"
    (extent_text i.extent)
    (if i.nullable then "nullable" else "non-null")
    (if i.writable then "writable" else "read-only")
    (match i.lifetime with
     | Call -> "call"
     | Object -> "object"
     | Program -> "program")
    (match i.aliasing with
     | Unique -> "unique"
     | Identity -> "identity")
    (decider i.why.by)
    i.why.because
;;

let rec type_text t =
  match Type.kind t with
  | Unit -> "void"
  | Scalar d -> Marshal.dtype_name d
  | String -> "string"
  | Enum e -> "enum " ^ qualified (Enum.scope e) (Enum.name e)
  | Struct s -> "struct " ^ qualified (Struct.scope s) (Struct.name s)
  | Handle c -> "class " ^ qualified (Class.scope c) (Class.name c)
  | Optional t -> "optional<" ^ type_text t ^ ">"
  | Pointer (t, i) -> "pointer<" ^ type_text t ^ "; " ^ indirection_text i ^ ">"
  | Variant ts -> "variant<" ^ String.concat ", " (List.map type_text ts) ^ ">"
  | Array (t, extent) ->
    "array<"
    ^ type_text t
    ^ (match extent with
       | None -> ""
       | Some n -> ", " ^ string_of_int n)
    ^ ">"
  | Callback (ret, args) ->
    "(" ^ String.concat ", " (List.map type_text args) ^ ") -> " ^ type_text ret
  | Accessor t -> "accessor<" ^ type_text t ^ ">"
  | Tuple ts -> "tuple<" ^ String.concat ", " (List.map type_text ts) ^ ">"
;;

let parent_text = function
  | Self -> "the object it came from"
  | Param n -> Printf.sprintf "parameter %d" n
  | Static -> "static storage"
  | Unknown -> "unknown"
;;

let ownership_text = function
  | Owned -> "owned"
  | Borrowed p -> "borrowed from " ^ parent_text p
  | Shared -> "shared"
  | Weak -> "weak"
;;

let access_text (a : access) =
  Printf.sprintf
    "%s, %s, %s"
    (ownership_text a.own)
    (if a.writable then "writable" else "read-only")
    (if a.nullable then "nullable" else "non-null")
;;

let invocation_text = function
  | CallingThread -> "on the calling thread"
  | AnyThread -> "possibly on another thread"
;;

let direction_text = function
  | In -> "in"
  | Out -> "out"
  | InOut -> "in/out"
;;

let use_lines indent label (u : type_use) extra =
  Printf.sprintf
    "%s%s: %s%s; %s\n%s    %s: %s\n"
    indent
    label
    (type_text u.ty)
    extra
    (access_text u.access)
    indent
    (decider u.why.by)
    u.why.because
;;

let kind_text = function
  | Free -> "free function"
  | Ctor c -> "constructor of " ^ qualified (Class.scope c) (Class.name c)
  | Dtor c -> "release of " ^ qualified (Class.scope c) (Class.name c)
  | Method c -> "method of " ^ qualified (Class.scope c) (Class.name c)
  | Getter c -> "field getter of " ^ qualified (Class.scope c) (Class.name c)
  | Setter c -> "field setter of " ^ qualified (Class.scope c) (Class.name c)
  | ToValue c | ToValueMethod c -> "value extractor for " ^ qualified (Class.scope c) (Class.name c)
  | FromValue c -> "value factory for " ^ qualified (Class.scope c) (Class.name c)
;;

let describe_function f =
  let explain_constraints b (use : type_use) =
    (match use.invocation with
     | None -> ()
     | Some invocation ->
       Printf.bprintf
         b
         "      invocation: %s (%s: %s)\n"
         (invocation_text invocation.context)
         (decider invocation.why.by)
         invocation.why.because);
    List.iter
      (fun (item : constraint_fact) ->
         let fact = item.why in
         Printf.bprintf b "      %s: %s\n" (decider fact.by) fact.because)
      use.constraints
  in
  let o = Function.origin f in
  let b = Buffer.create 256 in
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  p "%s\n" (function_name f);
  p "  kind: %s\n  export symbol: %s\n" (kind_text (Function.kind f)) (Function.export_symbol f);
  p
    "  source: %s%s\n  decided by: %s (%s)\n"
    o.source_name
    (if o.loc = "" then "" else " at " ^ o.loc)
    (decider o.decided_by)
    o.reason;
  p
    "  throws: %s\n"
    (match Function.throws f with
     | [] -> "no nameable std::exception type found"
     | ts -> String.concat ", " ts);
  List.iter
    (fun (pa : param) ->
       Buffer.add_string
         b
         (use_lines
            "  "
            pa.name
            pa.ty
            (if pa.dir = In then "" else " [" ^ direction_text pa.dir ^ "]"));
       explain_constraints b pa.ty)
    (Function.params f);
  Buffer.add_string b (use_lines "  " "result" (Function.ret f) "");
  explain_constraints b (Function.ret f);
  Buffer.contents b
;;

let describe_class api c =
  let members fs = String.concat "" (List.map (fun f -> "    " ^ function_name f ^ "\n") fs) in
  let o = Class.origin c in
  let conversions =
    Class.methods c @ Api.functions api
    |> List.filter_map (fun f ->
      match Function.kind f with
      | (ToValue owner | ToValueMethod owner) when Class.equal c owner ->
        Some (Printf.sprintf "  extract value: %s\n" (function_name f))
      | FromValue owner when Class.equal c owner ->
        Some (Printf.sprintf "  reconstruct from value: %s\n" (function_name f))
      | _ -> None)
    |> List.sort String.compare
    |> String.concat ""
  in
  let inheritance label classes =
    match classes with
    | [] -> ""
    | _ ->
      let names = List.map (fun cls -> qualified (Class.scope cls) (Class.name cls)) classes in
      Printf.sprintf "  %s: %s\n" label (String.concat ", " names)
  in
  Printf.sprintf
    "class %s\n\
    \  type symbol: %s\n\
    \  copyable: %b\n\
    \  source: %s at %s\n\
    \  decided by: %s (%s)\n\
     %s%s  constructors:\n\
     %s  release: %s\n\
    \  methods:\n\
     %s  fields:\n\
     %s%s"
    (qualified (Class.scope c) (Class.name c))
    (Class.type_symbol c)
    (Class.copyable c)
    o.source_name
    o.loc
    (decider o.decided_by)
    o.reason
    (inheritance "bases" (Class.bases c))
    (inheritance "upcasts" (Class.upcasts c))
    (members (Class.ctors c))
    (Function.export_symbol (Class.release c))
    (members (Class.methods c))
    (members (Class.accessors c))
    conversions
;;

let describe_enum e =
  let origin = Enum.origin e in
  let decision =
    match origin.decided_by with
    | Inferred -> ""
    | Inline | Config ->
      Printf.sprintf "  decided by: %s (%s)\n" (decider origin.decided_by) origin.reason
  in
  Printf.sprintf
    "enum %s\n  values: %s\n%s"
    (qualified (Enum.scope e) (Enum.name e))
    (String.concat
       ", "
       (List.map
          (fun (x : enumerator) -> Printf.sprintf "%s = %d" x.name x.value)
          (Enum.enumerators e)))
    decision
;;

let describe_struct s =
  let o = Struct.origin s in
  let decision =
    match o.decided_by with
    | Inferred -> ""
    | Inline | Config -> Printf.sprintf "  decided by: %s (%s)\n" (decider o.decided_by) o.reason
  in
  Printf.sprintf
    "struct %s\n  fields: %s\n%s"
    (qualified (Struct.scope s) (Struct.name s))
    (String.concat
       ", "
       (List.map
          (fun (f : field) -> Printf.sprintf "%s: %s" f.name (type_text f.ty))
          (Struct.fields s)))
    decision
;;

let all_functions api =
  Api.functions api
  @ List.concat_map
      (fun c -> Class.ctors c @ Class.methods c @ Class.accessors c @ [ Class.release c ])
      (Api.classes api)
;;

let describe g name =
  let api = Graph.root g in
  let matches qualified (origin : origin) = qualified = name || origin.source_name = name in
  let texts =
    List.map
      describe_function
      (List.filter (fun f -> matches (function_name f) (Function.origin f)) (all_functions api))
    @ List.map
        (describe_class api)
        (List.filter
           (fun c -> matches (qualified (Class.scope c) (Class.name c)) (Class.origin c))
           (Api.classes api))
    @ List.map
        describe_enum
        (List.filter
           (fun e -> matches (qualified (Enum.scope e) (Enum.name e)) (Enum.origin e))
           (Api.enums api))
    @ List.map
        describe_struct
        (List.filter
           (fun s -> matches (qualified (Struct.scope s) (Struct.name s)) (Struct.origin s))
           (Api.structs api))
  in
  match texts with
  | [] -> None
  | ts -> Some (String.concat "\n" ts)
;;
