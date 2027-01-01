open Gad
module C = Lang.C
module M = Gad.Marshal

let arg_name (module T : Hooks.S) ty = T.prefix ^ "arg_" ^ T.helper ty
let ret_name (module T : Hooks.S) ty = T.prefix ^ "ret_" ^ T.helper ty
let arg_call ?(fn = "fn") target ty ~value ~path = C.call (arg_name target ty) [ value; fn; path ]
let ret_call ?(fn = "fn") target ty ~value = C.call (ret_name target ty) [ value; fn ]
let raw text = C.Raw text
let return e = C.Return (Some e)
let memset_v = raw "memset(&v, 0, sizeof v);"
let try_name (module T : Hooks.S) ty = T.prefix ^ "try_arg_" ^ T.helper ty

let try_call target ty ~value ~into ~path =
  C.call (try_name target ty) [ value; "&" ^ into; "verdict"; path ]
;;

let accept target ty ~value ~into ~path =
  C.If ("!" ^ try_call target ty ~value ~into ~path, [ C.Return (Some "0") ], [])
;;

let rec guard cleanup stmts = List.map (guard_stmt cleanup) stmts

and guard_stmt cleanup = function
  | C.Return (Some "0") -> C.Block (cleanup @ [ C.Return (Some "0") ])
  | C.If (cond, yes, no) -> C.If (cond, guard cleanup yes, guard cleanup no)
  | C.For loop -> C.For { loop with body = guard cleanup loop.body }
  | C.Switch (scrutinee, cases, default) ->
    C.Switch
      ( scrutinee
      , List.map (fun (c : C.case) -> { c with body = guard cleanup c.body }) cases
      , guard cleanup default )
  | C.Block stmts -> C.Block (guard cleanup stmts)
  | C.Macro m -> C.Macro { m with body = guard cleanup m.body }
  | stmt -> stmt
;;

let accepted = [ C.Assign ("*out", "v"); C.Return (Some "1") ]

let try_func (module T : Hooks.S) ?(suffix = "") ?(extra = []) ty ~ctype body =
  C.Func
    { attrs = T.attrs
    ; ret = "int"
    ; name = try_name (module T) ty ^ suffix
    ; params =
        [ { C.ty = T.value_type; name = "x" }
        ; { ty = ctype ^ " *"; name = "out" }
        ; { ty = T.verdict_type ^ " *"; name = "verdict" }
        ; { ty = "const char *"; name = "arg" }
        ]
        @ extra
    ; body
    }
;;

let raising_func (module T : Hooks.S) ?(suffix = "") ?(extra = []) ty ~ctype =
  let extra_names = List.map (fun (p : C.param) -> p.name) extra in
  C.Func
    { attrs = T.attrs
    ; ret = ctype
    ; name = arg_name (module T) ty ^ suffix
    ; params =
        [ { C.ty = T.value_type; name = "x" }
        ; { ty = "const char *"; name = "fn" }
        ; { ty = "const char *"; name = "arg" }
        ]
        @ extra
    ; body =
        [ C.decl ctype "v"
        ; C.Decl { ty = T.verdict_type; name = "verdict"; init = Some "{ 0 }" }
        ; C.If
            ( "!"
              ^ C.call
                  (try_name (module T) ty ^ suffix)
                  ([ "x"; "&v"; "&verdict"; "arg" ] @ extra_names)
            , [ T.raise_verdict ]
            , [] )
        ; C.Return (Some "v")
        ]
    }
;;

let output_func (module T : Hooks.S) ty body =
  C.Func
    { attrs = T.attrs
    ; ret = T.value_type
    ; name = ret_name (module T) ty
    ; params = [ { C.ty = Type.c_name ty; name = "v" }; { ty = "const char *"; name = "fn" } ]
    ; body
    }
;;

let upper_dtype d = "XP_" ^ String.uppercase_ascii (M.dtype_name d)

let range_test (r : M.range) v =
  Printf.sprintf
    "(uint64_t)((int64_t)%s - %s) <= (uint64_t)(%s - %s)"
    v
    (C.int_literal r.lo)
    (C.int_literal r.hi)
    (C.int_literal r.lo)
;;

let between (r : M.range) = Printf.sprintf "must be a whole number between %d and %d" r.lo r.hi

let expected_description (module T : Hooks.S) d =
  match M.integer_range d with
  | Some { lo; hi } -> Printf.sprintf "a whole number between %d and %d" lo hi
  | None -> if d = Bool then T.Scalar.boolean else "a number"
;;

let cell_cost cell =
  match Overload.rank cell with
  | Exact | Impossible -> 0
  | Widened -> 1
  | Checked -> 2
;;

let cell_stmts (module T : Hooks.S) ~store d cell =
  let value = if d = Bool then "(uint8_t)(v != 0)" else Printf.sprintf "(%s)v" (M.c_type d) in
  match cell with
  | M.Identity | Widen -> [ store value ]
  | Check_int r ->
    [ C.If ("!(" ^ range_test r "v" ^ ")", [ T.reject (between r) ], []); store value ]
  | Float_to_int r ->
    [ C.If
        ( Printf.sprintf "!(v >= %d.0 && v <= %d.0 && v == (double)(int64_t)v)" r.lo r.hi
        , [ T.reject (between r) ]
        , [] )
    ; store value
    ]
  | Check_float32 ->
    [ C.If ("isfinite(v) && fabs(v) > FLT_MAX", [ T.reject "is too large for a 32-bit float" ], [])
    ; store value
    ]
  | Reject -> []
;;

let native_of (module T : Hooks.S) native =
  List.find (fun (n : Hooks.native) -> n.native = native) T.Scalar.natives
;;

let scalar target d =
  let (module T : Hooks.S) = target in
  let ctype = M.c_type d in
  let input =
    let cases =
      List.filter_map
        (fun (n : Hooks.native) ->
           match M.argument n.native d with
           | M.Reject -> None
           | cell ->
             Some
               { C.label = n.tag
               ; body =
                   [ n.load; C.If (n.is_na, [ T.reject "must not be NA" ], []) ]
                   @ T.note_cost (cell_cost cell)
                   @ cell_stmts
                       target
                       ~store:(fun value ->
                         C.Block [ C.Assign ("*out", value); C.Return (Some "1") ])
                       d
                       cell
               })
        T.Scalar.natives
    in
    C.Func
      { attrs = T.attrs
      ; ret = "int"
      ; name = T.prefix ^ "try_arg_" ^ M.dtype_name d
      ; params =
          [ { C.ty = T.value_type; name = "x" }
          ; { ty = ctype ^ " *"; name = "out" }
          ; { ty = T.verdict_type ^ " *"; name = "verdict" }
          ; { ty = "const char *"; name = "arg" }
          ]
      ; body =
          [ T.Scalar.single
          ; C.Switch (T.Scalar.discriminant, cases, [ T.wrong_kind (expected_description target d) ])
          ; raw "return 0; /* not reached */"
          ]
      }
  in
  let raising =
    C.Func
      { attrs = T.attrs
      ; ret = ctype
      ; name = T.prefix ^ "arg_" ^ M.dtype_name d
      ; params =
          [ { C.ty = T.value_type; name = "x" }
          ; { ty = "const char *"; name = "fn" }
          ; { ty = "const char *"; name = "arg" }
          ]
      ; body =
          [ C.decl ctype "v"
          ; C.Decl { ty = T.verdict_type; name = "verdict"; init = Some "{ 0 }" }
          ; C.If
              ( "!"
                ^ C.call (T.prefix ^ "try_arg_" ^ M.dtype_name d) [ "x"; "&v"; "&verdict"; "arg" ]
              , [ T.raise_verdict ]
              , [] )
          ; C.Return (Some "v")
          ]
      }
  in
  let output =
    let native, check = T.Scalar.represent d in
    let n = native_of target native in
    let guard =
      match check with
      | Some r ->
        [ C.If
            ( "!(" ^ range_test r "v" ^ ")"
            , [ T.result_error
                  (Printf.sprintf
                     "is outside the range %s represents exactly (%d to %d)"
                     T.consumer
                     r.lo
                     r.hi)
              ]
            , [] )
        ]
      | None -> [ raw "(void)fn;" ]
    in
    C.Func
      { attrs = T.attrs
      ; ret = T.value_type
      ; name = T.prefix ^ "ret_" ^ M.dtype_name d
      ; params = [ { C.ty = ctype; name = "v" }; { ty = "const char *"; name = "fn" } ]
      ; body = guard @ [ return (n.box (n.store "v")) ]
      }
  in
  [ input; raising; output ]
;;

let enum target ty e =
  let (module T : Hooks.S) = target in
  let table = T.prefix ^ T.helper ty in
  let n = List.length (Enum.enumerators e) in
  [ C.Table
      { decl = Printf.sprintf "%s const %s %s[]" (String.concat " " T.attrs) T.Enum.table_type table
      ; entries =
          List.map
            (fun (en : enumerator) ->
               Printf.sprintf "{%s, %s}" (C.string en.name) (C.int_literal en.value))
            (Enum.enumerators e)
          @ [ "{NULL, 0}" ]
      }
  ; try_func target ty ~ctype:"int64_t" [ return (T.Enum.read ~table ~count:n) ]
  ; raising_func target ty ~ctype:"int64_t"
  ; C.Func
      { attrs = T.attrs
      ; ret = T.value_type
      ; name = ret_name target ty
      ; params = [ { C.ty = "int64_t"; name = "v" }; { ty = "const char *"; name = "fn" } ]
      ; body = [ return (T.Enum.write ~table ~count:n) ]
      }
  ]
;;

let aggregate_input target ty ~count ~member =
  let (module T : Hooks.S) = target in
  let c = Type.c_name ty in
  [ try_func
      target
      ty
      ~ctype:c
      ([ C.decl c "v" ]
       @ (if count > 0 then [ T.Aggregate.path_storage ] else [])
       @ [ memset_v; T.Aggregate.check_list count ]
       @ member
       @ accepted)
  ; raising_func target ty ~ctype:c
  ]
;;

let unused_output = [ raw "(void)v;"; raw "(void)fn;" ]

let record target ty s =
  let (module T : Hooks.S) = target in
  let fields = Struct.fields s in
  let n = List.length fields in
  let member =
    List.concat_map
      (fun (f : field) ->
         [ T.Aggregate.field_path f.name
         ; C.Block
             (T.Aggregate.field f.name ~var:"member"
              @ [ accept target f.ty ~value:"member" ~into:("v." ^ f.name) ~path:"label" ])
         ])
      fields
  in
  aggregate_input target ty ~count:n ~member
  @ [ output_func
        target
        ty
        (T.Aggregate.record_begin (List.map (fun (f : field) -> f.name) fields)
         @ List.mapi
             (fun i (f : field) ->
                T.Aggregate.set_slot i (ret_call target f.ty ~value:("v." ^ f.name)))
             fields
         @ (if n = 0 then unused_output else [])
         @ T.Aggregate.record_end (Some s))
    ]
  @ T.Aggregate.record_extras ty s
;;

let tuple target ty elements =
  let (module T : Hooks.S) = target in
  let n = List.length elements in
  let member =
    List.concat
      (List.mapi
         (fun i t ->
            [ T.Aggregate.element_path i
            ; accept
                target
                t
                ~value:(T.Aggregate.element_input i)
                ~into:(Printf.sprintf "v.e%d" i)
                ~path:"label"
            ])
         elements)
  in
  aggregate_input target ty ~count:n ~member
  @ [ output_func
        target
        ty
        (T.Aggregate.tuple_begin n
         @ List.mapi
             (fun i t ->
                T.Aggregate.set_slot i (ret_call target t ~value:(Printf.sprintf "v.e%d" i)))
             elements
         @ (if n = 0 then unused_output else [])
         @ T.Aggregate.tuple_end)
    ]
;;

let optional target ty element =
  let (module T : Hooks.S) = target in
  let c = Type.c_name ty in
  [ try_func
      target
      ty
      ~ctype:c
      ([ C.decl c "v"
       ; memset_v
       ; C.If (T.Aggregate.is_absent element, accepted, [])
       ; raw "v.has_value = 1;"
       ]
       @ T.penalize [ accept target element ~value:"x" ~into:"v.value" ~path:"arg" ]
       @ accepted)
  ; raising_func target ty ~ctype:c
  ; output_func
      target
      ty
      [ C.If ("!v.has_value", [ return (T.Aggregate.absent element) ], [])
      ; return (ret_call target element ~value:"v.value")
      ]
  ]
;;

let variant target ty alternatives =
  let (module T : Hooks.S) = target in
  let c = Type.c_name ty in
  let indexed = List.mapi (fun i t -> i, t, T.Variant.class_id t) alternatives in
  let alt cls =
    List.find_map (fun (i, t, id) -> if id = Some cls then Some (i, t) else None) indexed
  in
  let take (i, t) =
    [ C.Assign ("v.index", string_of_int i) ]
    @ T.penalize [ accept target t ~value:"x" ~into:(Printf.sprintf "v.value.v%d" i) ~path:"arg" ]
    @ accepted
  in
  let case_body = function
    | Hooks.Prefer ids -> Option.map take (List.find_map alt ids)
    | Split { test; yes; no } ->
      (match alt yes, alt no with
       | Some s, Some t -> Some ([ C.If (test, take s, []) ] @ take t)
       | Some a, None | None, Some a -> Some (take a)
       | None, None -> None)
  in
  let cases =
    List.filter_map
      (fun (tag, case) -> Option.map (fun body -> { C.label = tag; body }) (case_body case))
      T.Variant.cases
  in
  let expected = String.concat " or " (List.filter_map (fun (_, _, id) -> id) indexed) in
  [ try_func
      target
      ty
      ~ctype:c
      [ C.decl c "v"
      ; memset_v
      ; C.Switch (T.Scalar.discriminant, cases, [ raw "break;" ])
      ; T.wrong_kind expected
      ]
  ; raising_func target ty ~ctype:c
  ; output_func
      target
      ty
      [ C.Switch
          ( "v.index"
          , List.mapi
              (fun i t ->
                 { C.label = string_of_int i
                 ; body = [ return (ret_call target t ~value:(Printf.sprintf "v.value.v%d" i)) ]
                 })
              alternatives
          , [ raw "break;" ] )
      ; T.result_error "is a variant with no valid alternative"
      ; return T.Variant.none
      ]
  ]
;;

let tagged_variant target ty alternatives =
  let (module T : Hooks.S) = target in
  let c = Type.c_name ty in
  [ try_func
      target
      ty
      ~ctype:c
      ([ C.Decl { ty = c; name = "v"; init = Some "{ 0 }" }; T.Aggregate.check_list 2 ]
       @ T.Aggregate.field "index" ~var:"tag"
       @ T.Aggregate.field "value" ~var:"value"
       @ [ C.If
             ( T.Variant.index_valid "tag"
             , [ C.Switch
                   ( T.Variant.index_value "tag"
                   , List.mapi
                       (fun i t ->
                          { C.label = string_of_int (i + 1)
                          ; body =
                              [ C.Assign ("v.index", string_of_int i) ]
                              @ T.penalize
                                  [ accept
                                      target
                                      t
                                      ~value:"value"
                                      ~into:(Printf.sprintf "v.value.v%d" i)
                                      ~path:"arg"
                                  ]
                              @ accepted
                          })
                       alternatives
                   , [] )
               ]
             , [] )
         ; T.reject "variant index must be a one-based integer identifying an alternative"
         ])
  ; raising_func target ty ~ctype:c
  ; output_func
      target
      ty
      (T.Aggregate.record_begin [ "index"; "value" ]
       @ [ C.Switch
             ( "v.index"
             , List.mapi
                 (fun i t ->
                    { C.label = string_of_int i
                    ; body =
                        [ T.Aggregate.set_slot
                            1
                            (ret_call target t ~value:(Printf.sprintf "v.value.v%d" i))
                        ; raw "break;"
                        ]
                    })
                 alternatives
             , [ T.result_error "is a variant with no valid alternative" ] )
         ; T.Aggregate.set_slot 0 (T.Variant.box_index "v.index + 1")
         ]
       @ T.Aggregate.record_end None)
  ]
;;

let is_vector kind =
  match kind with
  | Scalar _ | String | Enum _ -> true
  | _ -> false
;;

(* Converts the [count] elements of [x] into [into], an expression in [i]. *)
let elements target elem ~into =
  let (module T : Hooks.S) = target in
  let kind = T.Collection.vector_kind elem in
  let loop body =
    C.For
      { init = C.Decl { ty = T.Collection.index_type; name = "i"; init = Some "0" }
      ; cond = "i < count"
      ; step = "++i"
      ; body
      }
  in
  match Kinds.kind elem with
  | Scalar d ->
    let cases =
      List.filter_map
        (fun (n : Hooks.native) ->
           match M.argument n.native d with
           | M.Reject -> None
           | cell ->
             let store value = C.Assign (into, value) in
             let statements =
               match cell with
               | M.Check_int _ ->
                 [ raw "low = v < low ? v : low;"
                 ; raw "high = v > high ? v : high;"
                 ; store ("(" ^ M.c_type d ^ ")v")
                 ]
               | _ -> cell_stmts target ~store d cell
             in
             let pass load =
               [ C.decl ~init:load n.element_type "v"
               ; C.If (n.is_element_na, [ T.reject "must not contain NA" ], [])
               ]
               @ statements
             in
             let range_check =
               match cell with
               | M.Check_int r ->
                 [ C.If
                     ( Printf.sprintf
                         "count != 0 && (low < %s || high > %s)"
                         (C.int_literal r.lo)
                         (C.int_literal r.hi)
                     , [ T.reject
                           (Printf.sprintf "must contain only values between %d and %d" r.lo r.hi)
                       ]
                     , [] )
                 ]
               | _ -> []
             in
             Some
               { C.label = n.tag
               ; body =
                   (match cell_cost cell with
                    | 0 -> []
                    | cost -> [ C.If ("count != 0", T.note_cost cost, []) ])
                   @ (match cell with
                      | M.Check_int _ -> [ raw "int low = INT_MAX, high = INT_MIN;" ]
                      | _ -> [])
                   @ n.each pass
                   @ range_check
                   @ [ raw "break;" ]
               })
        T.Scalar.natives
    in
    [ C.Switch (T.Scalar.discriminant, cases, [ T.wrong_kind (expected_description target d) ]) ]
  | _ ->
    [ loop
        (T.Collection.with_item ~kind ~index:"i" (fun item ~cleanup ->
           guard
             cleanup
             (match Kinds.kind elem with
              | Handle _ -> T.Handle.read item ~var:"element" @ [ C.Assign (into, "element") ]
              | _ -> [ accept target elem ~value:item ~into ~path:"arg" ])))
    ]
;;

let collection_input target ty elem extent ~accessor =
  let (module T : Hooks.S) = target in
  let ct = Type.c_name ty
  and ec = Type.c_name elem
  and name = T.helper ty in
  let kind = T.Collection.vector_kind elem in
  let matrix =
    match Kinds.kind elem with
    | Array (inner, _) -> is_vector (Kinds.kind inner)
    | _ -> false
  in
  let dtype =
    match Kinds.kind elem with
    | Scalar d -> upper_dtype d
    | _ -> "XP_RECORD"
  in
  let view =
    match Kinds.kind elem with
    | Scalar d when not accessor -> T.Collection.view d
    | _ -> []
  in
  let assign =
    [ C.Assign
        ( "*out"
        , if accessor then T.Collection.accessor_result ~name else T.Collection.array_result ~dtype
        )
    ; C.Return (Some "1")
    ]
  in
  let scoped =
    T.Collection.alloc ~c_type:ec
    @ elements target elem ~into:"data[i]"
    @ (if matrix then T.Collection.end_matrix else [])
    @ assign
  in
  let sized =
    match extent with
    | Some n ->
      [ C.If (Printf.sprintf "(size_t)count != %d" n, [ T.reject "has the wrong extent" ], []) ]
    | None -> []
  in
  let table =
    T.Collection.table_input
      ~element:elem
      ~column:(fun field ~into ~cleanup -> guard cleanup (elements target field ~into))
      ~ready:(sized @ T.Collection.alloc ~c_type:ec)
      ~finish:assign
  in
  let body =
    table
    @ (if matrix then T.Collection.begin_matrix else [])
    @ (if matrix then guard T.Collection.end_matrix else Fun.id)
        (T.Collection.length ~kind @ sized @ view @ scoped)
  in
  let extra = if accessor then [] else T.Collection.extra_params in
  let suffix = if accessor then "" else "_with_storage" in
  let main = try_func target ty ~suffix ~extra ~ctype:ct body in
  let raising = raising_func target ty ~suffix ~extra ~ctype:ct in
  let plain =
    if accessor
    then []
    else
      [ try_func
          target
          ty
          ~ctype:ct
          [ return
              (C.call
                 (try_name target ty ^ "_with_storage")
                 [ "x"; "out"; "verdict"; "arg"; "NULL" ])
          ]
      ; raising_func target ty ~ctype:ct
      ]
  in
  (if accessor
   then List.map (fun f -> C.Func f) (T.Collection.accessor_functions ~name ~element:ec)
   else [])
  @ (main :: raising :: plain)
;;

(* Checks a scalar the provider returned and stores it as the consumer holds it. *)
let store_scalar target d ~value ~into =
  let (module T : Hooks.S) = target in
  let native, check = T.Scalar.represent d in
  let n = native_of target native in
  (match check with
   | Some r ->
     [ C.If
         ( "!(" ^ range_test r value ^ ")"
         , [ T.result_error
               (Printf.sprintf "contains an integer outside %s's exact range" T.consumer)
           ]
         , [] )
     ]
   | None -> [])
  @ [ C.Assign (into, n.store value) ]
;;

let collection_output target ty elem ~accessor =
  let (module T : Hooks.S) = target in
  let ec = Type.c_name elem in
  let kind = T.Collection.vector_kind elem in
  let matrix =
    match Kinds.kind elem with
    | Array (inner, _) -> is_vector (Kinds.kind inner)
    | _ -> false
  in
  let dtype =
    match Kinds.kind elem with
    | Scalar d -> upper_dtype d
    | _ -> "XP_RECORD"
  in
  let storage, dense =
    match Kinds.kind elem with
    | Scalar d ->
      let native, _ = T.Scalar.represent d in
      let n = native_of target native in
      [ T.Collection.storage n ], if d = F64 && not accessor then T.Collection.dense_copy else []
    | _ -> [], []
  in
  let store =
    match Kinds.kind elem with
    | Scalar d -> store_scalar target d ~value:"item" ~into:"output[i]"
    | String | Enum _ -> T.Collection.set_string (ret_call target elem ~value:"item")
    | _ -> [ T.Collection.set_item (ret_call target elem ~value:"item") ]
  in
  let size = T.Collection.size ~accessor ~dtype in
  let get = T.Collection.get ~accessor ~element:ec in
  match T.Collection.table_output ~element:elem ~size ~get ~scalar:(store_scalar target) with
  | Some body -> [ output_func target ty body ]
  | None ->
    [ output_func
        target
        ty
        ([ C.decl ~init:size "size_t" "count" ]
         @ T.Collection.alloc_result ~kind
         @ storage
         @ dense
         @ [ C.For
               { init = C.Decl { ty = "size_t"; name = "i"; init = Some "0" }
               ; cond = "i < count"
               ; step = "++i"
               ; body = [ C.decl ec "item" ] @ get @ store
               }
           ]
         @ (if matrix then [ T.Collection.rows_to_matrix ] else [])
         @ T.Collection.finish)
    ]
;;

let value_handle target ty cls =
  let (module T : Hooks.S) = target in
  [ try_func
      target
      ty
      ~ctype:"xp_value_handle"
      (T.Handle.read "x" ~var:"handle"
       @ [ C.Assign ("*out", "(xp_value_handle){ handle, 0, NULL }"); C.Return (Some "1") ])
  ; raising_func target ty ~ctype:"xp_value_handle"
  ; C.Func
      { attrs = T.attrs
      ; ret = T.value_type
      ; name = ret_name target ty
      ; params = [ { C.ty = "xp_value_handle"; name = "v" }; { ty = "const char *"; name = "fn" } ]
      ; body = [ raw "(void)fn;"; return (T.Handle.retain cls "v") ]
      }
  ]
;;

let collection target ty elem extent ~accessor =
  collection_input target ty elem extent ~accessor @ collection_output target ty elem ~accessor
;;

let emit target b ~leaf types =
  let (module T : Hooks.S) = target in
  let emitted = Hashtbl.create 16 in
  let first ty =
    let name = T.helper ty in
    if Hashtbl.mem emitted name
    then false
    else (
      Hashtbl.add emitted name ();
      true)
  in
  let add items =
    Buffer.add_string b (C.print items);
    Buffer.add_string b "\n"
  in
  List.iter
    (fun ty ->
       if T.supported ty
       then (
         match T.kind ty with
         | Scalar d -> add (scalar target d)
         | Enum e -> add (enum target ty e)
         | Struct s -> add (record target ty s)
         | Tuple ts -> add (tuple target ty ts)
         | Optional t -> add (optional target ty t)
         | Variant ts ->
           add (if T.Variant.tagged ts then tagged_variant target ty ts else variant target ty ts)
         | Array (t, extent) -> if first ty then add (collection target ty t extent ~accessor:false)
         | Accessor t ->
           (match Kinds.handle_collection ty with
            | Some cls ->
              add
                (collection_input target ty t None ~accessor:true
                 @ List.map (fun f -> C.Func f) (T.Handle.collection_return ~name:(T.helper ty) cls)
                )
            | None -> add (collection target ty t None ~accessor:true))
         | Handle cls when Type.c_name ty = "xp_value_handle" -> add (value_handle target ty cls)
         | _ -> leaf b ty))
    types
;;
