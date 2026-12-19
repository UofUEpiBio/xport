module Kinds = Xport_backend_common.Kinds
module Overload = Xport_backend_common.Overload
module Operators = Xport_backend_common.Operators
module Select = Xport_backend_common.Select
module R = Xport_lang.R
open R_names
open Gad

let is_handle ty =
  match Kinds.kind ty with
  | Handle _ -> true
  | _ -> false
;;

let handle_class ty =
  match Kinds.kind ty with
  | Handle c -> Some c
  | _ -> None
;;

let r6_reserved =
  [ "initialize"; "clone"; "release"; ".ptr"; "self"; "private"; "super"; ".__enclos_env__" ]
;;

let id name = R.Id name
let null = R.Lit "NULL"
let x = R.Id "x"
let call = R.call
let function_of formals body = R.Fun (List.map (fun f -> f, None) formals, body)
let self_ptr = R.Dollar (id "self", ".ptr")
let package library = R.named "PACKAGE" (R.Str library)

let rec transform_handles ~input ty value =
  let mapper t =
    match transform_handles ~input t x with
    | Some expr -> function_of [ "x" ] [ expr ]
    | None -> null
  in
  let members named =
    R.Call (id ".xp_map_members", [ R.arg value; R.arg (R.Call (id "list", named)) ])
  in
  if not (Kinds.contains_value_handles ty)
  then None
  else (
    match Kinds.kind ty with
    | Handle cls ->
      Some (if input then call ".xp_ptr" [ value ] else call ".xp_wrap" [ id (r_class cls); value ])
    | Array (inner, _) | Accessor inner -> Some (call "lapply" [ value; mapper inner ])
    | Optional inner -> Some (call ".xp_map_optional" [ value; mapper inner ])
    | Struct s ->
      Some (members (List.map (fun (f : field) -> R.named f.name (mapper f.ty)) (Struct.fields s)))
    | Tuple ts -> Some (members (List.map (fun t -> R.arg (mapper t)) ts))
    | Variant ts -> Some (call ".xp_map_variant" [ value; call "list" (List.map mapper ts) ])
    | Unit | Scalar _ | String | Enum _ | Pointer _ | Callback _ -> None)
;;

let callback_value ~input ty value =
  let ty = Option.value ~default:ty (Kinds.callback_inout ty) in
  match handle_class ty with
  | Some cls ->
    Some (if input then call ".xp_ptr" [ value ] else call ".xp_wrap" [ id (r_class cls); value ])
  | None -> transform_handles ~input ty value
;;

let as_mapper = function
  | None -> null
  | Some expr -> function_of [ "x" ] [ expr ]
;;

let callback_arguments ~input args =
  let mappings = List.map (fun ty -> callback_value ~input ty x) args in
  if List.for_all Option.is_none mappings
  then None
  else Some (call ".xp_map_members" [ x; call "list" (List.map as_mapper mappings) ])
;;

let callback_result ~input ret args =
  let result = callback_value ~input ret x in
  let updates =
    List.mapi
      (fun i ty ->
         Option.map (fun child -> i, callback_value ~input child x) (Kinds.callback_inout ty))
      args
    |> List.filter_map Fun.id
  in
  match updates with
  | [] -> result
  | updates ->
    let fields =
      Option.to_list (Option.map (fun expr -> R.named "result" (as_mapper (Some expr))) result)
      @ List.filter_map
          (fun (i, mapping) ->
             Option.map
               (fun expr -> R.named (Printf.sprintf "arg%d" (i + 1)) (as_mapper (Some expr)))
               mapping)
          updates
    in
    if fields = []
    then None
    else Some (R.Call (id ".xp_map_members", [ R.arg x; R.arg (R.Call (id "list", fields)) ]))
;;

let shim_value ty arg =
  match Kinds.kind ty with
  | Handle _ -> call ".xp_ptr" [ arg ]
  | Accessor _ when Kinds.handle_collection ty <> None -> call "lapply" [ arg; id ".xp_ptr" ]
  | _ -> Option.value ~default:arg (transform_handles ~input:true ty arg)
;;

let argument (p : param) =
  let arg = id p.name in
  match Kinds.kind p.ty.ty with
  | Callback (ret, args) ->
    let arguments = callback_arguments ~input:false args in
    let result = callback_result ~input:true ret args in
    (match arguments, result with
     | None, None -> arg
     | _ -> call ".xp_wrap_callback" [ arg; as_mapper arguments; as_mapper result ])
  | _ -> shim_value p.ty.ty arg
;;

let formals_of = Overload.formals
let formal_names f = List.map (fun (p : param) -> p.name) (formals_of f)

let call_native ~library f =
  let receiver = if Xport_backend_common.Call_plan.has_receiver f then [ R.arg self_ptr ] else [] in
  R.Call
    ( id ".Call"
    , (R.arg (R.Str (c_function f)) :: receiver)
      @ List.map (fun p -> R.arg (argument p)) (formals_of f)
      @ [ package library ] )
;;

let res = id "res"
let result_field = R.Dollar (res, "result")

let body ~library f =
  let c = call_native ~library f in
  let ret = Function.ret f in
  let wrap_collection cls value =
    call "lapply" [ value; function_of [ "x" ] [ call ".xp_wrap" [ id (r_class cls); x ] ] ]
  in
  let output_collections =
    List.filter_map
      (fun (p : param) ->
         if Xport_backend_common.Call_plan.gives_output p
         then (
           let target = R.Index (res, R.Str p.name) in
           let mapped =
             match Kinds.handle_collection p.ty.ty with
             | Some cls -> Some (wrap_collection cls target)
             | None -> transform_handles ~input:false p.ty.ty target
           in
           Option.map (fun expr -> R.Assign (target, expr)) mapped)
         else None)
      (Function.params f)
  in
  let results mapping = [ R.Assign (res, c) ] @ mapping @ output_collections @ [ res ] in
  let replace_result expr = R.Assign (R.Raw "res[\"result\"]", call "list" [ expr ]) in
  match Kinds.kind ret.ty with
  | Accessor _ when Kinds.handle_collection ret.ty <> None ->
    let cls = Option.get (Kinds.handle_collection ret.ty) in
    let wrap = wrap_collection cls in
    if Xport_backend_common.Call_plan.has_outputs f
    then results [ R.Assign (result_field, wrap result_field) ]
    else [ wrap c ]
  | Callback (result, args) ->
    let wrap value =
      let named label = function
        | None -> []
        | Some expr -> [ R.named label (as_mapper (Some expr)) ]
      in
      R.Call
        ( id ".xp_callback"
        , [ R.arg value
          ; R.arg (R.Str (R_types.callback_invoke ret.ty))
          ; R.arg (R.Lit (string_of_int (List.length args)))
          ; R.arg (R.Str library)
          ]
          @ named "map_arguments" (callback_arguments ~input:true args)
          @ named "map_result" (callback_result ~input:false result args) )
    in
    if Xport_backend_common.Call_plan.has_outputs f
    then results [ replace_result (wrap result_field) ]
    else [ wrap c ]
  | _ ->
    (match Xport_backend_common.Call_plan.has_outputs f, handle_class ret.ty with
     | false, Some cls -> [ call ".xp_wrap" [ id (r_class cls); c ] ]
     | false, None ->
       if Xport_backend_common.Call_plan.is_unit ret.ty
       then [ call "invisible" [ c ] ]
       else [ Option.value ~default:c (transform_handles ~input:false ret.ty c) ]
     | true, Some cls ->
       results [ replace_result (call ".xp_wrap" [ id (r_class cls); result_field ]) ]
     | true, None ->
       let output =
         transform_handles ~input:false ret.ty result_field
         |> Option.map (fun expr -> R.Assign (result_field, expr))
         |> Option.to_list
       in
       if output = [] && output_collections = [] then [ c ] else results output)
;;

let assign_handle expr = R.Assign (self_ptr, expr)

let value_independent dtype =
  List.for_all
    (fun native -> Overload.rank (Gad.Marshal.argument native dtype) <> Overload.Checked)
    [ Gad.Marshal.Logical; Int32; Float64 ]
;;

let sketchable_element element =
  match Kinds.kind element with
  | Scalar d -> value_independent d
  | String -> true
  | _ -> false
;;

let rec sketchable ty =
  match Kinds.kind ty with
  | Scalar d -> value_independent d
  | String | Handle _ | Callback _ -> true
  | Optional child -> sketchable child
  | Array (element, None) | Accessor element -> sketchable_element element
  | _ -> false
;;

let score ~library ty =
  match R_types.score_routine ty with
  | Some routine ->
    R.Call (id ".Call", [ R.arg (R.Str routine); R.arg (shim_value ty x); package library ])
  | None ->
    (match Kinds.kind ty with
     | Callback _ ->
       R.If
         ( R.Binary ("||", call "is.function" [ x ], call "is.null" [ x ])
         , [ R.Lit "0" ]
         , [ R.Lit "Inf" ] )
     | _ -> R.Lit "Inf")
;;

let dispatch ?(args = call "list" [ id "..." ]) ?(receiver = false) ~library ~label ~body candidates
  =
  let candidate f =
    let scores =
      List.map
        (fun (p : param) ->
           let test = score ~library p.ty.ty in
           function_of
             [ "x" ]
             ((if p.ty.access.nullable
               then [ R.If (call "is.null" [ x ], [ call "return" [ R.Lit "0" ] ], []) ]
               else [])
              @ [ test ]))
        (formals_of f)
    in
    let receiver_score =
      if receiver then Printf.sprintf "%dL" (Overload.receiver_rank ~candidates f) else "0L"
    in
    let names = List.map (fun n -> R.Str n) (formal_names f) in
    R.Call
      ( id "list"
      , [ R.named "formals" (if names = [] then call "character" [] else call "c" names)
        ; R.named "scorers" (call "list" scores)
        ; R.named "receiver" (R.Lit receiver_score)
        ] )
  in
  let cacheable =
    List.for_all
      (fun f -> List.for_all (fun (p : param) -> sketchable p.ty.ty) (formals_of f))
      candidates
  in
  (* The table is built once at first call and keyed by its own text. *)
  let table =
    R.Call
      ( id "list"
      , [ R.named "cacheable" (R.Lit (if cacheable then "TRUE" else "FALSE"))
        ; R.named "candidates" (call "list" (List.map candidate candidates))
        ] )
  in
  let table_id = Digest.to_hex (Digest.string (R.print table)) in
  let invoke f = function_of (List.map (fun (p : param) -> p.name) (formals_of f)) (body f) in
  R.Call
    ( id ".xp_overload"
    , [ R.arg (R.Str label)
      ; R.arg args
      ; R.arg (call ".xp_table" [ R.Str table_id; function_of [] [ table ] ])
      ; R.arg (function_of [ "i" ] [ call "switch" (id "i" :: List.map invoke candidates) ])
      ]
      @ if receiver then [ R.arg self_ptr ] else [] )
;;

let formals_for f = List.map (fun n -> n, None) (formal_names f)
let function_ ~library f = R.Assign (id (r_function f), R.Fun (formals_for f, body ~library f))
let method_ ~library f = R.named (Function.name f) (R.Fun (formals_for f, body ~library f))

let overloaded_function ~library = function
  | [ f ] -> function_ ~library f
  | f :: _ as fs ->
    let name = r_function f in
    R.Assign
      (id name, function_of [ "..." ] [ dispatch ~library ~label:name ~body:(body ~library) fs ])
  | [] -> assert false
;;

let overloaded_method ~library = function
  | [ f ] -> method_ ~library f
  | f :: _ as fs ->
    let name = Function.name f in
    let receiver =
      List.exists Overload.receiver_writable fs
      && List.exists (fun f -> not (Overload.receiver_writable f)) fs
    in
    R.named
      name
      (function_of [ "..." ] [ dispatch ~receiver ~library ~label:name ~body:(body ~library) fs ])
  | [] -> assert false
;;

let adopt_handle otherwise =
  R.If
    ( R.Unary ("!", call "is.null" [ id ".handle" ])
    , [ R.Assign (self_ptr, id ".handle") ]
    , otherwise )
;;

let initialize_plain ~library c ctors =
  let handle = [ ".handle", Some null ] in
  match ctors with
  | [ ctor ] ->
    R.named
      "initialize"
      (R.Fun
         (formals_for ctor @ handle, [ adopt_handle [ assign_handle (call_native ~library ctor) ] ]))
  | [] ->
    R.named
      "initialize"
      (R.Fun
         ( handle
         , [ adopt_handle
               [ call
                   "stop"
                   [ R.Str
                       (Printf.sprintf
                          "%s cannot be created from R: it has no usable constructor"
                          (r_class c))
                   ]
               ]
           ] ))
  | ctors ->
    R.named
      "initialize"
      (R.Fun
         ( ("...", None) :: handle
         , [ adopt_handle
               [ assign_handle
                   (dispatch
                      ~library
                      ~label:(r_class c)
                      ~body:(fun f -> [ call_native ~library f ])
                      ctors)
               ]
           ] ))
;;

let initialize ~library c ctors =
  let normal, overrides = List.partition (fun f -> Function.name f = "new") ctors in
  match overrides with
  | [] -> initialize_plain ~library c normal
  | first :: _ ->
    let prefix = ".override." in
    let names =
      List.filter_map
        (fun n ->
           if String.starts_with ~prefix n
           then Some (String.sub n (String.length prefix) (String.length n - String.length prefix))
           else None)
        (formal_names first)
    in
    let setup =
      R.Assign
        ( id ".callbacks"
        , call ".xp_overrides" [ id ".overrides"; call "c" (List.map (fun n -> R.Str n) names) ] )
    in
    let dispatch_regular = function
      | [ f ] -> R.Call (R.Fun (formals_for f, [ call_native ~library f ]), [ R.arg (id "...") ])
      | calls ->
        dispatch ~library ~label:(r_class c) ~body:(fun f -> [ call_native ~library f ]) calls
    in
    (* Override arguments have reserved names, so they never consume constructor positionals. *)
    let override_call =
      dispatch
        ~args:(call "c" [ call "list" [ id "..." ]; id ".callbacks" ])
        ~library
        ~label:(r_class c)
        ~body:(fun f -> [ call_native ~library f ])
        overrides
    in
    let overridden = [ setup; assign_handle override_call ] in
    let otherwise =
      if normal = []
      then overridden
      else
        [ R.If
            ( call "is.null" [ id ".overrides" ]
            , [ assign_handle (dispatch_regular normal) ]
            , overridden )
        ]
    in
    R.named
      "initialize"
      (R.Fun
         ( ("...", None) :: (".handle", Some null) :: [ ".overrides", Some null ]
         , [ adopt_handle otherwise ] ))
;;

let release_method ~library c =
  R.named
    "release"
    (function_of
       []
       [ call
           "invisible"
           [ R.Call
               ( id ".Call"
               , [ R.arg (R.Str (c_function (Class.release c))); R.arg self_ptr; package library ]
               )
           ]
       ])
;;

let active_binding ~library getter setter =
  let name = Function.name getter in
  let write =
    match setter with
    | Some s -> body ~library s @ [ call "invisible" [ id "self" ] ]
    | None -> [ call "stop" [ R.Str (name ^ " is read-only") ] ]
  in
  R.named
    name
    (function_of [ "value" ] [ R.If (call "missing" [ id "value" ], body ~library getter, write) ])
;;

let class_ ~library c ~ctors ~methods ~accessors =
  let is_kind pick f = pick (Function.kind f) in
  let getters =
    List.filter
      (is_kind (function
         | Getter _ -> true
         | _ -> false))
      accessors
  in
  let setter_of g =
    List.find_opt
      (fun f ->
         is_kind
           (function
             | Setter _ -> true
             | _ -> false)
           f
         && Function.name f = Function.name g)
      accessors
  in
  let public =
    (R.named ".ptr" null
     :: initialize ~library c ctors
     :: List.map (overloaded_method ~library) (Overload.groups Function.name methods))
    @ [ release_method ~library c ]
  in
  let active = List.map (fun g -> active_binding ~library g (setter_of g)) getters in
  R.Assign
    ( id (r_class c)
    , R.Call
        ( R.Raw "R6::R6Class"
        , [ R.arg (R.Str (r_class c)); R.named "public" (R.Call (id "list", public)) ]
          @ if active = [] then [] else [ R.named "active" (R.Call (id "list", active)) ] ) )
;;

let operators methods =
  List.map
    (fun (o : Operators.t) -> (if o.op = "%" then "%%" else o.op), o.unary, o.member)
    (Operators.of_methods methods)
;;

let ops (v : Select.view) =
  let c = v.owner in
  match operators v.view_methods with
  | [] -> None
  | entries ->
    let cls = r_class c in
    let e1 = id "e1"
    and e2 = id "e2" in
    let branch (op, unary, member) =
      R.If
        ( R.Binary
            ( "&&"
            , R.Binary ("==", id ".Generic", R.Str op)
            , if unary then call "missing" [ e2 ] else R.Unary ("!", call "missing" [ e2 ]) )
        , [ call "return" [ R.Call (R.Dollar (e1, member), if unary then [] else [ R.arg e2 ]) ] ]
        , [] )
    in
    Some
      (R.Assign
         ( id ("Ops." ^ cls)
         , function_of
             [ "e1"; "e2" ]
             ([ R.If
                  ( R.Unary ("!", call "inherits" [ e1; R.Str cls ])
                  , [ call "return" [ call "NextMethod" [] ] ]
                  , [] )
              ]
              @ List.map branch entries
              @ [ call "NextMethod" [] ]) ))
;;

let struct_ ~library (s, ty) =
  let names = List.map (fun (f : field) -> f.name) (Struct.fields s) in
  R.Assign
    ( id (r_struct s)
    , R.Fun
        ( List.map (fun n -> n, None) names
        , [ R.Call
              ( id ".Call"
              , [ R.arg (R.Str (R_types.struct_constructor ty))
                ; R.arg (R.Call (R.Raw "base::list", List.map (fun n -> R.named n (id n)) names))
                ; package library
                ] )
          ] ) )
;;

let print_struct ~library s =
  let class_name = s3_class ~library s in
  R.Assign
    ( id ("print." ^ class_name)
    , function_of
        [ "x"; "..." ]
        [ R.Call (R.Raw "base::cat", [ R.arg (R.Str ("<" ^ class_name ^ ">\n")) ])
        ; R.Call
            ( R.Raw "base::print.default"
            , [ R.arg (R.Call (R.Raw "base::unclass", [ R.arg x ])); R.arg (id "...") ] )
        ; R.Call (R.Raw "base::invisible", [ R.arg x ])
        ] )
;;

let generate ~library ~functions ~classes ~structs ~print_structs =
  let definitions =
    List.map (overloaded_function ~library) (Overload.groups r_function functions)
    @ List.map
        (fun (v : Select.view) ->
           class_
             ~library
             v.owner
             ~ctors:v.view_ctors
             ~methods:v.view_methods
             ~accessors:v.view_accessors)
        classes
    @ List.filter_map ops classes
    @ List.map (struct_ ~library) structs
    @ List.map (print_struct ~library) print_structs
  in
  "# Generated by xport, do not edit.\n\n"
  ^ String.concat "\n" (List.map (fun d -> R.print d ^ "\n") definitions)
;;
