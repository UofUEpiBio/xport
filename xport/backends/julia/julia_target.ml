module M = Gad.Marshal
module Derive = Xport_backend_common.Derive
module Hooks = Xport_backend_common.Hooks
module Callback = Xport_backend_common.Callback
module C = Lang.C
module Select = Xport_backend_common.Select
module Plan = Xport_backend_common.Call_plan
module Naming = Xport_backend_common.Naming
module Kinds = Xport_backend_common.Kinds
open Julia_names
open Julia_profile
open Julia_types
open Gad

let each_element ~bulk ~element_at body =
  let pass load =
    C.For
      { init = C.Decl { ty = "int64_t"; name = "i"; init = Some "0" }
      ; cond = "i < count"
      ; step = "++i"
      ; body = body load
      }
  in
  [ C.Raw bulk; C.If ("input != NULL", [ pass "input[i]" ], [ pass (element_at "i") ]) ]
;;

let natives : Hooks.native list =
  [ { native = M.Float64
    ; tag = "XP_JL_REAL"
    ; load = C.Raw "double v = xp_jl_real(x);"
    ; is_na = "0"
    ; is_element_na = "0"
    ; element_type = "double"
    ; each =
        each_element ~bulk:"const double *input = xp_jl_float64_data(x);" ~element_at:(fun i ->
          "xp_jl_real_at(x, " ^ i ^ ")")
    ; store = (fun v -> v)
    ; box = (fun v -> "xp_jl_box_real(" ^ v ^ ")")
    }
  ; { native = M.Int32
    ; tag = "XP_JL_INTEGER"
    ; load = C.Raw "int v = xp_jl_integer(x);"
    ; is_na = "0"
    ; is_element_na = "0"
    ; element_type = "int"
    ; each =
        each_element ~bulk:"const int *input = xp_jl_int32_data(x);" ~element_at:(fun i ->
          "xp_jl_integer_at(x, " ^ i ^ ")")
    ; store = (fun v -> v)
    ; box = (fun v -> "xp_jl_box_integer(" ^ v ^ ")")
    }
  ; { native = M.Logical
    ; tag = "XP_JL_LOGICAL"
    ; load = C.Raw "int v = xp_jl_logical(x);"
    ; is_na = "0"
    ; is_element_na = "0"
    ; element_type = "int"
    ; each =
        each_element ~bulk:"const int *input = NULL;" ~element_at:(fun i ->
          "xp_jl_logical_at(x, " ^ i ^ ")")
    ; store = (fun v -> "(" ^ v ^ " != 0)")
    ; box = (fun v -> "jl_box_bool(" ^ v ^ ")")
    }
  ]
;;

let eval text = C.Eval text
let body_name f = c_function f ^ "_body"
let decl_value name init = C.decl ~init "jl_value_t *" name

let keep_alive f =
  match Plan.parent f with
  | Receiver -> "arg0"
  | Argument n -> Printf.sprintf "arg%d" n
  | Nothing -> "jl_nothing"
;;

let convert (part : Plan.part) ~fn ~handle ~parent ~value =
  if Plan.has_holder part.use.ty
  then handle
  else if part.is_result && Plan.borrows_collection part.use
  then
    Printf.sprintf
      "xp_jl_ret_%s_with_parent(%s, %s, %s, %d)"
      (helper part.use.ty)
      value
      fn
      parent
      (if part.use.access.writable then 0 else 1)
  else ret_call part.use.ty value fn
;;

let build_result f ~fn ~handle ~parent ~var =
  let ps = Plan.parts f in
  match ps with
  | [] -> [ C.Return (Some "jl_nothing") ]
  | [ one ] when one.is_result && not (Plan.has_outputs f) ->
    [ C.Return (Some (convert one ~fn ~handle ~parent ~value:(var one.var))) ]
  | ps ->
    [ C.Raw
        (Printf.sprintf
           "static const char *const names[] = {%s};"
           (String.concat ", " (List.map (fun (x : Plan.part) -> c_string x.label) ps)))
    ; decl_value "list" (Printf.sprintf "xp_jl_slots(%d)" (List.length ps))
    ]
    @ List.mapi
        (fun i part ->
           eval
             (Printf.sprintf
                "xp_jl_set_slot(list, %d, %s)"
                i
                (convert part ~fn ~handle ~parent ~value:(var part.var))))
        ps
    @ [ C.Return (Some "xp_jl_record(list, names)") ]
;;

let shim_bind (plan : Plan.result_plan) f =
  (match plan.handle with
   | Some _ ->
     [ eval "xp_jl_set_handle_pointer(handle, out.ptr)"
     ; C.If ("out.ptr == NULL", [ C.Assign ("handle", "jl_nothing") ], [])
     ]
   | None -> [])
  @
  if plan.callback_result
  then
    [ C.Assign ("*xp_jl_callback_result(handle, " ^ callback_tag (Function.ret f).ty ^ ")", "out")
    ; C.If ("out.fn == NULL", [ C.Assign ("handle", "jl_nothing") ], [])
    ]
  else []
;;

let shim_holder_result (_ : Plan.result_plan) = [ C.Return (Some "handle") ]

let shim_assembled_result (_ : Plan.result_plan) f =
  build_result f ~fn:"fn" ~handle:"handle" ~parent:"jl_nothing" ~var:(fun v -> v)
;;

let shim_deferred_result (_ : Plan.result_plan) f =
  let name = c_function f in
  let ps = Plan.parts f in
  let ret = Function.ret f in
  let ctx_type = "struct xp_jl_call_" ^ name in
  let parent = if Plan.borrows_collection ret then "c->parent" else "jl_nothing" in
  let fields =
    [ "\tconst char *fn;" ]
    @ (if parent <> "jl_nothing" then [ "\tjl_value_t *parent;" ] else [])
    @ List.concat_map
        (fun (part : Plan.part) ->
           if Plan.has_holder part.use.ty
           then [ "\tjl_value_t *handle;" ]
           else [ Printf.sprintf "\t%s %s;" (Type.c_name part.use.ty) part.var ])
        ps
  in
  let thunk =
    [ C.Text (Printf.sprintf "%s {\n%s\n};\n" ctx_type (String.concat "\n" fields))
    ; C.Func
        { attrs = [ "static" ]
        ; ret = "jl_value_t *"
        ; name = "xp_jl_convert_" ^ name
        ; params = [ { C.ty = "void *"; name = "data" } ]
        ; body =
            [ C.decl ~init:(Printf.sprintf "(%s *)data" ctx_type) (ctx_type ^ " *") "c"
            ; C.decl ~init:"c->fn" "const char *" "fn"
            ; eval "(void)fn"
            ]
            @ build_result f ~fn:"fn" ~handle:"c->handle" ~parent ~var:(fun v -> "c->" ^ v)
        }
    ]
  in
  let convert = Printf.sprintf "xp_jl_convert_then_release(xp_jl_convert_%s, &ctx, release)" name in
  let closing =
    [ C.decl ctx_type "ctx"; C.Assign ("ctx.fn", c_string (Naming.function_label f)) ]
    @ (if Plan.borrows_collection ret then [ C.Assign ("ctx.parent", keep_alive f) ] else [])
    @ List.concat_map
        (fun (part : Plan.part) ->
           if Plan.has_holder part.use.ty
           then [ C.Assign ("ctx.handle", "handle") ]
           else [ C.Assign ("ctx." ^ part.var, part.var) ])
        ps
    @ [ C.Return (Some convert) ]
  in
  thunk, closing
;;

let target ~struct_name : (module Hooks.S) =
  (module struct
    let kind = Kinds.kind
    let supported ty = type_problem ty = None && Kinds.callback_inout ty = None
    let helper = helper
    let consumer = "Julia"
    let prefix = "xp_jl_"
    let value_type = "jl_value_t *"
    let attrs = [ "XP_JL_UNUSED"; "static" ]
    let verdict_type = "xp_jl_verdict"
    let raise_verdict = eval "xp_jl_raise_verdict(fn, &verdict)"
    let result_error msg = eval [%string "xp_jl_result_error(fn, %{c_string msg})"]

    let reject msg =
      C.Block [ eval [%string "xp_jl_reject(verdict, arg, %{c_string msg})"]; C.Return (Some "0") ]
    ;;

    let wrong_kind expected =
      C.Block
        [ eval [%string "xp_jl_not_kind(verdict, x, arg, %{c_string expected})"]
        ; C.Return (Some "0")
        ]
    ;;

    let penalize statements =
      [ C.Block
          ((C.decl ~init:"xp_jl_cost_enter(verdict)" "const double" "outer" :: statements)
           @ [ eval "xp_jl_cost_leave(verdict, outer, 1)" ])
      ]
    ;;

    let note_cost cost =
      if cost = 0 then [] else [ eval [%string "xp_jl_note_cost(verdict, %{cost#Int})"] ]
    ;;

    let fail_unless condition = C.If ("!" ^ condition, [ C.Return (Some "0") ], [])

    module Scalar = struct
      let natives = natives
      let discriminant = "xp_jl_tag(x)"
      let single = C.Raw "(void)arg;"

      let represent d =
        let plan = Julia_marshal.result d in
        plan.native, plan.check
      ;;

      let boolean = "true or false"
    end

    module Enum = struct
      let table_type = "xp_jl_enumerator"

      let read ~table ~count =
        [%string "xp_jl_try_enum(x, %{table}, %{count#Int}, out, verdict, arg)"]
      ;;

      let write ~table ~count = [%string "xp_jl_ret_enum(v, %{table}, %{count#Int}, fn)"]
    end

    module Aggregate = struct
      let check_list n = fail_unless [%string "xp_jl_list(x, %{n#Int}, verdict, arg)"]

      let field name ~var =
        [ decl_value var "jl_nothing"
        ; fail_unless [%string "xp_jl_try_field(x, %{c_string name}, &%{var}, verdict, arg)"]
        ]
      ;;

      let element_input i = [%string "xp_jl_nth(x, %{i#Int})"]
      let path_storage = C.Raw "char label[256];"

      let field_path name =
        eval [%string "snprintf(label, sizeof label, \"%s.%s\", arg, %{c_string name})"]
      ;;

      let element_path i =
        eval [%string "snprintf(label, sizeof label, \"%s[%d]\", arg, %{i + 1#Int})"]
      ;;

      let record_begin names =
        let n = List.length names in
        let quoted = List.map c_string names @ if n = 0 then [ "NULL" ] else [] in
        [ C.Raw [%string "static const char *const names[] = {%{String.concat \", \" quoted}};"]
        ; decl_value "out" [%string "xp_jl_slots(%{n#Int})"]
        ]
      ;;

      let tuple_end = [ C.Return (Some "xp_jl_tuple(out)") ]
      let plain_record_end = [ C.Return (Some "xp_jl_record(out, names)") ]

      let record_end = function
        | None -> plain_record_end
        | Some s ->
          (match struct_name s with
           | None -> plain_record_end
           | Some name -> [ C.Return (Some [%string "xp_jl_struct(out, %{c_string name})"]) ])
      ;;

      let record_extras _ _ = []
      let tuple_begin n = [ decl_value "out" [%string "xp_jl_slots(%{n#Int})"] ]
      let set_slot i value = eval [%string "xp_jl_set_slot(out, %{i#Int}, %{value})"]
      let absent _ = "jl_nothing"
      let is_absent _ = "xp_jl_is_absent(x)"
    end

    module Variant = struct
      let tagged ts = variant_problem ts <> None
      let class_id ty = Option.map class_name (class_of ty)

      let cases =
        [ "XP_JL_LOGICAL", Hooks.Prefer [ class_name Lgl ]
        ; "XP_JL_INTEGER", Prefer [ class_name Int; class_name Dbl ]
        ; "XP_JL_REAL", Prefer [ class_name Dbl; class_name Int ]
        ; "XP_JL_STRING", Prefer [ class_name Str ]
        ; "XP_JL_SYMBOL", Prefer [ class_name Sym ]
        ; "XP_JL_RECORD", Prefer [ class_name Record ]
        ; "XP_JL_TUPLE", Prefer [ class_name Tup ]
        ]
      ;;

      let none = "jl_nothing"
      let index_valid tag = [%string "xp_jl_index_valid(%{tag})"]
      let index_value tag = [%string "xp_jl_index_value(%{tag})"]
      let box_index value = [%string "jl_box_int64(%{value})"]
    end

    module Handle = struct
      let read value ~var =
        [ C.decl "xp_handle" var
        ; fail_unless [%string "xp_jl_try_handle(%{value}, &%{var}, verdict, arg)"]
        ]
      ;;

      let retain cls value =
        [%string
          "xp_jl_retain_callback_handle(%{value}, &%{Class.type_symbol cls}, %{finalizer cls})"]
      ;;

      let collection_return ~name cls =
        let with_parent = "xp_jl_ret_" ^ name ^ "_with_parent" in
        [ { C.attrs = [ "XP_JL_UNUSED"; "static" ]
          ; ret = "jl_value_t *"
          ; name = with_parent
          ; params =
              [ { C.ty = "xp_accessor"; name = "v" }
              ; { ty = "const char *"; name = "fn" }
              ; { ty = "jl_value_t *"; name = "parent" }
              ; { ty = "int"; name = "read_only" }
              ]
          ; body =
              [ C.decl ~init:"xp_jl_accessor_size(v, fn)" "size_t" "count"
              ; decl_value "result" "xp_jl_alloc_vector(XP_JL_LIST, xp_jl_result_length(count, fn))"
              ; C.For
                  { init = C.Decl { ty = "size_t"; name = "i"; init = Some "0" }
                  ; cond = "i < count"
                  ; step = "++i"
                  ; body =
                      [ decl_value
                          "handle"
                          [%string
                            "xp_jl_prepare_handle(&%{Class.type_symbol cls}, parent, %{finalizer \
                             cls})"]
                      ; C.If ("read_only", [ eval "xp_jl_mark_read_only(handle)" ], [])
                      ; C.decl ~init:"{ NULL, NULL }" "xp_handle" "item"
                      ; eval "xp_jl_accessor_get(v, i, &item, fn)"
                      ; C.If
                          ( "item.ptr != NULL"
                          , [ eval "xp_jl_set_handle_pointer(handle, item.ptr)"
                            ; eval "xp_jl_set_slot(result, i, handle)"
                            ]
                          , [] )
                      ]
                  }
              ; C.Return (Some "result")
              ]
          }
        ; { C.attrs = [ "XP_JL_UNUSED"; "static" ]
          ; ret = "jl_value_t *"
          ; name = "xp_jl_ret_" ^ name
          ; params = [ { C.ty = "xp_accessor"; name = "v" }; { ty = "const char *"; name = "fn" } ]
          ; body = [ C.Return (Some [%string "%{with_parent}(v, fn, jl_nothing, 0)"]) ]
          }
        ]
      ;;
    end

    module Callback = struct
      let context = [ C.decl ~init:"(xp_jl_callback_call *)data" "xp_jl_callback_call *" "c" ]
      let args = "c->args"

      let begin_arguments n =
        [ decl_value "args" [%string "xp_jl_slots(%{n#Int})"]
        ; C.decl ~init:"0" "size_t" "slot"
        ; eval "(void)slot"
        ]
      ;;

      let push_argument ~last:_ value = [ eval [%string "xp_jl_set_slot(args, slot++, %{value})"] ]
      let invoke = [ decl_value "result" "xp_jl_invoke_function(c->state->function, args)" ]

      let check_results n =
        eval [%string "xp_jl_check_list(result, %{n#Int}, \"callback\", \"result\")"]
      ;;

      let result = "result"
      let result_field name = [%string "xp_jl_field(result, %{name}, \"callback\", \"result\")"]

      let reject ~arg msg =
        eval [%string "xp_jl_argument_error(\"callback\", %{c_string arg}, %{c_string msg})"]
      ;;

      let read_handle value ~label =
        [%string "xp_jl_arg_handle(%{value}, \"callback\", %{c_string label})"]
      ;;

      let retain_handle = Handle.retain
      let status = "c->status"
      let error = "c->error"
      let sink = "c->sink"
      let sink_context = "c->context"
      let finish = [ C.Return (Some "jl_nothing") ]

      let body_func ~name body =
        { C.attrs = [ "static" ]
        ; ret = "jl_value_t *"
        ; name
        ; params = [ { C.ty = "void *"; name = "data" } ]
        ; body
        }
      ;;

      let trampoline ~name ~body ~sink_required =
        { C.attrs = [ "XP_JL_UNUSED"; "static" ]
        ; ret = "xp_status"
        ; name
        ; params =
            [ { C.ty = "void *"; name = "data" }
            ; { ty = "const void *const *"; name = "args" }
            ; { ty = "xp_callback_sink"; name = "sink" }
            ; { ty = "void *"; name = "context" }
            ; { ty = "xp_error **"; name = "error" }
            ]
        ; body =
            (if sink_required
             then [ C.If ("sink == NULL", [ C.Return (Some "XP_ERR_INVALID_ARGUMENT") ], []) ]
             else [])
            @ [ C.Return
                  (Some [%string "xp_jl_call_callback(data, args, sink, context, error, %{body})"])
              ]
        }
      ;;

      let lookup ~invoke =
        [ C.decl
            ~init:[%string "xp_jl_callback_result(handle, %{c_string invoke})"]
            "xp_callback *"
            "callback"
        ]
      ;;

      let holder_for_updates names =
        [ C.Raw
            [%string
              "static const char *const names[] = { %{String.concat \", \" (List.map c_string \
               names)} };"]
        ; decl_value "holder" [%string "xp_jl_slots(%{List.length names#Int})"]
        ]
      ;;

      let holder_single = [ decl_value "holder" "xp_jl_slots(1)" ]

      let borrowed_context n =
        [ C.Raw
            [%string
              "jl_value_t *parents[] = { %{String.concat \", \" (if n = 0 then [ \"NULL\" ] else \
               List.init n (Printf.sprintf \"arg%d\"))} };"]
        ; C.Raw [%string "xp_jl_borrowed_result result_context = { holder, parents, %{n#Int} };"]
        ]
      ;;

      let received ty = [%string "*(const %{Type.c_name ty} *)c->value"]

      let deliver ~slot value =
        eval [%string "xp_jl_set_slot((jl_value_t *)c->context, %{slot#Int}, %{value})"]
      ;;

      let deliver_borrowed cls =
        [ C.decl ~init:"(xp_jl_borrowed_result *)c->context" "xp_jl_borrowed_result *" "result"
        ; C.decl
            ~init:"*(const xp_callback_borrowed *)c->value"
            "const xp_callback_borrowed"
            "value"
        ; C.If
            ( "value.parent >= result->nparents"
            , [ eval "xp_jl_result_error(\"callback\", \"has an invalid result parent\")" ]
            , [] )
        ; eval
            [%string
              "xp_jl_set_slot(result->holder, 0, \
               xp_jl_retain_callback_handle_with_parent(value.handle, &%{Class.type_symbol cls}, \
               %{finalizer cls}, result->parents[value.parent]))"]
        ]
      ;;

      let receive ~name stmts =
        [ { C.attrs = [ "static" ]
          ; ret = "jl_value_t *"
          ; name = name ^ "_body"
          ; params = [ { C.ty = "void *"; name = "data" } ]
          ; body =
              (C.decl ~init:"(xp_jl_callback_call *)data" "xp_jl_callback_call *" "c" :: stmts)
              @ [ C.Return (Some "jl_nothing") ]
          }
        ; { C.attrs = [ "static" ]
          ; ret = "xp_status"
          ; name
          ; params =
              [ { C.ty = "void *"; name = "context" }
              ; { ty = "const void *"; name = "value" }
              ; { ty = "xp_error **"; name = "error" }
              ]
          ; body =
              [ C.Return
                  (Some
                     [%string "xp_jl_receive_callback_result(context, value, error, %{name}_body)"])
              ]
          }
        ]
      ;;

      let enter_provider =
        [ C.Raw "xp_jl_provider_region region;"; eval "xp_jl_provider_enter(&region)" ]
      ;;

      let leave_provider = [ eval "xp_jl_provider_leave(&region)" ]

      let settle =
        [ eval "xp_jl_drain_callbacks()"
        ; C.If
            ("status != XP_OK", [ eval "xp_jl_raise_export_error(\"callback\", status, error)" ], [])
        ]
      ;;

      (* The invoke routine is called straight from Julia, so a guarded entry point wraps it. *)
      let invoke_func ~name params body =
        { C.attrs = [ "XP_JL_UNUSED"; "static" ]
        ; ret = "jl_value_t *"
        ; name = name ^ "_body"
        ; params
        ; body
        }
      ;;

      let return_results ~updates ~unit_result =
        if updates
        then [ C.Return (Some "xp_jl_record(holder, names)") ]
        else if unit_result
        then [ C.Return (Some "jl_nothing") ]
        else [ C.Return (Some "xp_jl_get_slot(holder, 0)") ]
      ;;
    end

    module Shim = struct
      let name = body_name
      let label = Naming.function_label

      let formals indices =
        List.map (fun i -> { C.ty = "jl_value_t *"; name = Printf.sprintf "arg%d" i }) indices
      ;;

      let handle_argument i (pa : param) =
        [ C.decl
            ~init:[%string "xp_jl_arg_handle(arg%{i#Int}, fn, %{c_string pa.name})"]
            "xp_handle"
            (Plan.input_var i)
        ]
      ;;

      let callback_argument i (pa : param) =
        [ decl_value
            [%string "callback%{i#Int}"]
            [%string "xp_jl_prepare_callback_argument(arg%{i#Int}, fn, %{c_string pa.name})"]
        ; C.decl
            ~init:
              [%string "xp_jl_callback_argument(callback%{i#Int}, %{callback_trampoline pa.ty.ty})"]
            "xp_callback"
            (Plan.input_var i)
        ]
      ;;

      let array_argument i (pa : param) =
        [ C.Decl
            { ty = "xp_jl_array_storage"
            ; name = [%string "metadata%{i#Int}"]
            ; init =
                Some (if pa.dir = In && not pa.ty.access.writable then "{0, 0, 1}" else "{0, 0, 0}")
            }
        ; C.decl
            ~init:
              [%string
                "xp_jl_arg_%{helper pa.ty.ty}_with_storage(arg%{i#Int}, fn, %{c_string pa.name}, \
                 &metadata%{i#Int})"]
            "xp_array"
            (Plan.input_var i)
        ]
      ;;

      let before_call f =
        let ret = Function.ret f in
        (match Kinds.kind ret.ty with
         | Handle c ->
           [ decl_value
               "handle"
               [%string
                 "xp_jl_prepare_handle(&%{Class.type_symbol c}, %{keep_alive f}, %{finalizer c})"]
           ]
           @ if ret.access.writable then [] else [ eval "xp_jl_mark_read_only(handle)" ]
         | _ -> [])
        @ (if Plan.is_callback ret.ty
           then
             [ decl_value "handle" [%string "xp_jl_prepare_callback_result(%{callback_tag ret.ty})"]
             ]
           else [])
        @ [ C.Raw "xp_jl_provider_region region;"; eval "xp_jl_provider_enter(&region)" ]
      ;;

      let after_call ~has_callbacks f =
        (eval "xp_jl_provider_leave(&region)"
         :: List.filter_map
              (fun (i, (p : param)) ->
                 if Plan.is_callback p.ty.ty
                 then
                   Some
                     (C.If
                        ( [%string "callback%{i#Int} != jl_nothing"]
                        , [ eval [%string "xp_jl_finalize_callback_argument(callback%{i#Int})"] ]
                        , [] ))
                 else None)
              (Plan.inputs f))
        @ (if has_callbacks then [ eval "xp_jl_drain_callbacks()" ] else [])
        @ [ C.If ("status != XP_OK", [ eval "xp_jl_raise_export_error(fn, status, err)" ], []) ]
      ;;

      (* Julia copies a borrowed array result; there is no lazy view of provider memory. *)
      let snapshot _ = false
      let bind = shim_bind
      let snapshot_result _ = []
      let deferred_result = shim_deferred_result
      let holder_result = shim_holder_result
      let assembled_result = shim_assembled_result
    end

    module Collection = struct
      let index_type = "int64_t"

      let vector_kind elem =
        match Kinds.kind elem with
        | Scalar d ->
          (match (Julia_marshal.result d).native with
           | M.Logical -> "XP_JL_LOGICAL"
           | Int32 -> "XP_JL_INTEGER"
           | Float64 -> "XP_JL_REAL")
        | String -> "XP_JL_STRING"
        | Enum _ -> "XP_JL_SYMBOL"
        | _ -> "XP_JL_LIST"
      ;;

      let length ~kind =
        [ C.decl ~init:"0" "int64_t" "count"
        ; fail_unless [%string "xp_jl_try_length(x, %{kind}, &count, verdict, arg)"]
        ]
      ;;

      let begin_matrix =
        [ fail_unless "xp_jl_valid_rows(x, verdict, arg)"; C.Assign ("x", "xp_jl_matrix_rows(x)") ]
      ;;

      let end_matrix = []
      let rows_to_matrix = C.Assign ("result", "xp_jl_rows_matrix(result)")
      let extra_params = [ { C.ty = "xp_jl_array_storage *"; name = "metadata" } ]

      let alloc ~c_type =
        [ C.decl
            ~init:
              [%string "count == 0 ? NULL : (%{c_type} *)xp_jl_alloc((size_t)count, sizeof(*data))"]
            (c_type ^ " *")
            "data"
        ]
      ;;

      let view _ = []

      let with_item ~kind:_ ~index body =
        decl_value "item" [%string "xp_jl_item(x, %{index})"] :: body "item" ~cleanup:[]
      ;;

      let array_result ~dtype =
        [%string "xp_jl_collection_array(data, (size_t)count, %{dtype}, metadata)"]
      ;;

      let accessor_result ~name =
        [%string
          "(xp_accessor){xp_jl_collection_buffer(data, (size_t)count), xp_jl_size_%{name}, \
           xp_jl_get_%{name}, {NULL, NULL}}"]
      ;;

      let accessor_functions ~name ~element =
        [ { C.attrs = [ "static" ]
          ; ret = "xp_status"
          ; name = "xp_jl_size_" ^ name
          ; params =
              [ { C.ty = "void *"; name = "ctx" }
              ; { ty = "size_t *"; name = "out" }
              ; { ty = "xp_error **"; name = "err" }
              ]
          ; body = [ C.Return (Some "xp_jl_collection_size(ctx, out, err)") ]
          }
        ; { C.attrs = [ "static" ]
          ; ret = "xp_status"
          ; name = "xp_jl_get_" ^ name
          ; params =
              [ { C.ty = "void *"; name = "ctx" }
              ; { ty = "size_t"; name = "i" }
              ; { ty = "void *"; name = "out" }
              ; { ty = "xp_error **"; name = "err" }
              ]
          ; body =
              [ C.Return
                  (Some [%string "xp_jl_collection_get(ctx, i, out, err, sizeof(%{element}))"])
              ]
          }
        ]
      ;;

      let size ~accessor ~dtype =
        if accessor
        then "xp_jl_accessor_size(v, fn)"
        else [%string "xp_jl_array_size(v, %{dtype}, fn)"]
      ;;

      let alloc_result ~kind =
        [ decl_value
            "result"
            [%string "xp_jl_alloc_vector(%{kind}, xp_jl_result_length(count, fn))"]
        ]
      ;;

      let storage (n : Hooks.native) =
        let element =
          match n.native with
          | M.Logical -> "uint8_t"
          | Int32 -> "int32_t"
          | Float64 -> "double"
        in
        C.decl ~init:[%string "XP_JL_ARRAY_DATA(result, %{element})"] (element ^ " *") "output"
      ;;

      let dense_copy =
        [ C.If
            ("xp_jl_copy_dense_array(v, output, sizeof(*output))", [ C.Return (Some "result") ], [])
        ]
      ;;

      let get ~accessor ~element:_ =
        if accessor
        then [ eval "xp_jl_accessor_get(v, i, &item, fn)" ]
        else [ eval "xp_jl_array_get(v, i, &item, sizeof(item), fn)" ]
      ;;

      let set_string e = [ eval [%string "xp_jl_set_item(result, i, %{e})"] ]
      let set_item e = eval [%string "xp_jl_set_item(result, i, %{e})"]
      let finish = [ C.Return (Some "result") ]
      let table_input ~element:_ ~column:_ ~ready:_ ~finish:_ = []
      let table_output ~element:_ ~size:_ ~get:_ ~scalar:_ = None
    end
  end)
;;

let guard (f : C.func) =
  let inner = f.name in
  let name = String.sub inner 0 (String.length inner - String.length "_body") in
  let arguments = String.concat ", " (List.map (fun (p : C.param) -> p.name) f.params) in
  [ C.Func { f with attrs = [ "XP_JL_UNUSED"; "static" ] }
  ; C.Func
      { attrs = []
      ; ret = "jl_value_t *"
      ; name
      ; params = f.params
      ; body =
          [ C.Raw "xp_jl_frame frame;"
          ; C.Eval "xp_jl_push(&frame)"
          ; C.If
              ( "setjmp(frame.jump) == 0"
              , [ C.decl ~init:(C.call inner [ arguments ]) "jl_value_t *" "result"
                ; C.Eval "xp_jl_leave(&frame, &result)"
                ; C.Return (Some "result")
                ]
              , [] )
          ; C.Return (Some "xp_jl_unwind(&frame)")
          ]
      }
  ]
;;

let guarded_items items =
  List.concat_map
    (function
      | C.Func f
        when String.starts_with ~prefix:"xp_jl_invoke_" f.name
             && String.ends_with ~suffix:"_body" f.name -> guard f
      | item -> [ item ])
    items
;;

let handle_score ~classes cls routine =
  let derived =
    (cls, 0)
    :: List.filter_map
         (fun c ->
            if Class.equal c cls
            then None
            else
              Option.map
                (fun (_, distance) -> c, distance)
                (List.find_opt (fun (base, _) -> Class.equal base cls) (Select.base_distances c)))
         classes
  in
  [ C.Table
      { decl = [%string "static const xp_jl_distance %{routine}_derived[]"]
      ; entries =
          List.map
            (fun (c, distance) -> [%string "{&%{Class.type_symbol c}, %{distance#Int}}"])
            derived
          @ [ "{NULL, 0}" ]
      }
  ]
  @ guard
      { C.attrs = []
      ; ret = "jl_value_t *"
      ; name = routine ^ "_body"
      ; params = [ { C.ty = "jl_value_t *"; name = "x" } ]
      ; body = [ C.Return (Some [%string "xp_jl_score_handle(x, %{routine}_derived)"]) ]
      }
;;

let score_entry ty routine =
  guard
    { C.attrs = []
    ; ret = "jl_value_t *"
    ; name = routine ^ "_body"
    ; params = [ { C.ty = "jl_value_t *"; name = "x" } ]
    ; body =
        [ C.decl (Type.c_name ty) "v"
        ; C.Decl { ty = "xp_jl_verdict"; name = "verdict"; init = Some "{ 0 }" }
        ; C.Return
            (Some
               [%string
                 "xp_jl_keep(jl_box_float64(xp_jl_try_arg_%{helper ty}(x, &v, &verdict, \
                  \"argument\") ? verdict.cost : INFINITY))"])
        ]
    }
;;

let score_entries b ~classes types =
  let seen = Hashtbl.create 16 in
  List.iter
    (fun ty ->
       match score_routine ty with
       | Some routine when not (Hashtbl.mem seen routine) ->
         Hashtbl.add seen routine ();
         let items =
           match plain_handle ty with
           | Some cls -> handle_score ~classes cls routine
           | None -> score_entry ty routine
         in
         Buffer.add_string b (C.print items);
         Buffer.add_string b "\n"
       | _ -> ())
    types
;;

let emit b ~struct_name ~classes ~score_types types =
  let tgt = target ~struct_name in
  let leaf b ty =
    match Kinds.kind ty with
    | Callback (ret, args) ->
      Buffer.add_string b (C.print (guarded_items (Callback.emit tgt ty ~ret ~args)));
      Buffer.add_string b "\n"
    | _ -> ()
  in
  Derive.emit tgt b ~leaf types;
  score_entries b ~classes score_types
;;
