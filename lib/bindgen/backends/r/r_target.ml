module M = Gad.Marshal
module Derive = Xport_backend_common.Derive
module Hooks = Xport_backend_common.Hooks
module Callback = Xport_backend_common.Callback
module C = Lang.C
module Select = Xport_backend_common.Select
module Plan = Xport_backend_common.Call_plan
module Naming = Xport_backend_common.Naming
module Kinds = Xport_backend_common.Kinds
open R_names
open R_profile
open R_types
open Gad

let each_element ~element_type ~vector body =
  [ C.Macro
      { name = "ITERATE_BY_REGION_PARTIAL"
      ; args = [ "x"; "input"; "start"; "length"; element_type; vector; "0"; "count" ]
      ; body =
          [ C.For
              { init = C.Decl { ty = "R_xlen_t"; name = "i"; init = Some "start" }
              ; cond = "i < start + length"
              ; step = "++i"
              ; body = body "input[i - start]"
              }
          ]
      }
  ]
;;

let natives : Hooks.native list =
  [ { native = M.Float64
    ; tag = "REALSXP"
    ; load = C.Raw "double v = REAL(x)[0];"
    ; is_na = "isnan(v) && R_IsNA(v)"
    ; is_element_na = "XP_CHECK_NA_IN_REALVEC && isnan(v) && R_IsNA(v)"
    ; element_type = "double"
    ; each = each_element ~element_type:"double" ~vector:"REAL"
    ; store = (fun v -> "(double)" ^ v)
    ; box = (fun v -> "Rf_ScalarReal(" ^ v ^ ")")
    }
  ; { native = M.Int32
    ; tag = "INTSXP"
    ; load = C.Raw "int v = INTEGER(x)[0];"
    ; is_na = "v == NA_INTEGER"
    ; is_element_na = "v == NA_INTEGER"
    ; element_type = "int"
    ; each = each_element ~element_type:"int" ~vector:"INTEGER"
    ; store = (fun v -> "(int)" ^ v)
    ; box = (fun v -> "Rf_ScalarInteger(" ^ v ^ ")")
    }
  ; { native = M.Logical
    ; tag = "LGLSXP"
    ; load = C.Raw "int v = LOGICAL(x)[0];"
    ; is_na = "v == NA_LOGICAL"
    ; is_element_na = "v == NA_LOGICAL"
    ; element_type = "int"
    ; each = each_element ~element_type:"int" ~vector:"LOGICAL"
    ; store = (fun v -> v ^ " != 0")
    ; box = (fun v -> "Rf_ScalarLogical(" ^ v ^ ")")
    }
  ]
;;

let eval text = C.Eval text
let decl_sexp name init = C.decl ~init "SEXP" name

let view_f64 =
  [ C.Raw
      {|if (metadata != NULL && metadata->borrow && TYPEOF(x) == REALSXP && !ALTREP(x)) {
	const double *input = REAL_OR_NULL(x);
	if (input != NULL) {
		if (XP_CHECK_NA_IN_REALVEC && xp_r_any_na_real(input, count)) return xp_r_reject(verdict, arg, "must not contain NA");
		*out = xp_r_collection_array(input, (size_t)count, XP_F64, metadata);
		return 1;
	}
}|}
  ]
;;

let keep_alive f =
  match Plan.parent f with
  | Receiver -> "arg0"
  | Argument n -> Printf.sprintf "arg%d" n
  | Nothing -> "R_NilValue"
;;

(* The element types R can read where the export shim left them. *)
let readable_in_place element = Kinds.kind element = Scalar F64 || Kinds.kind element = Scalar I32

(* A container the export shim has copied or moved into a buffer of its own, or storage declared as a
   read-only view. *)
let own_buffer (use : type_use) =
  match Type.kind use.ty, use.access.own, use.layout with
  | Array _, Owned, (None | Some View) -> true
  | _ -> Policy.transfer ~stable_storage:true use = View { write_through = false }
;;

(* The only value a call returns, read where the export shim left it. *)
let snapshots f =
  let ret = Function.ret f in
  match Plan.has_outputs f, Kinds.kind ret.ty with
  | false, Array (element, _) -> own_buffer ret && readable_in_place element
  | _ -> false
;;

(* One of several values, sharing the release of the call. An output array is always the shim's copy. *)
let shares (part : Plan.part) =
  match Type.kind part.use.ty with
  | Array (element, _) -> readable_in_place element && ((not part.is_result) || own_buffer part.use)
  | _ -> false
;;

let shared_parts f = if Plan.has_outputs f then List.filter shares (Plan.parts f) else []
let uses_snapshots f = snapshots f || shared_parts f <> []

let convert (part : Plan.part) ~fn ~handle ~parent ~value =
  if Plan.has_holder part.use.ty
  then handle
  else if part.is_result && Plan.borrows_collection part.use
  then
    Printf.sprintf
      "xp_r_ret_%s_with_parent(%s, %s, %s, %d)"
      (helper part.use.ty)
      value
      fn
      parent
      (if part.use.access.writable then 0 else 1)
  else ret_call part.use.ty value fn
;;

let build_result f ~fn ~handle ~parent ~var ~protected =
  let ps = Plan.parts f in
  match ps with
  | [] -> [ C.Return (Some "R_NilValue") ]
  | [ one ] when one.is_result && not (Plan.has_outputs f) ->
    [ C.Return (Some (convert one ~fn ~handle ~parent ~value:(var one.var))) ]
  | ps ->
    let shared = shared_parts f in
    let value_of (part : Plan.part) =
      if List.mem part shared
      then Printf.sprintf "xp_r_share_snapshot(owner, %s, %s)" (var part.var) fn
      else convert part ~fn ~handle ~parent ~value:(var part.var)
    in
    let owner =
      if shared = [] then [] else [ decl_sexp "owner" "PROTECT(xp_r_take_release(c->release))" ]
    in
    [ C.Raw
        (Printf.sprintf
           "static const char *const names[] = {%s};"
           (String.concat ", " (List.map (fun (x : Plan.part) -> c_string x.label) ps)))
    ; decl_sexp "list" (Printf.sprintf "PROTECT(xp_r_alloc_list(%d, names))" (List.length ps))
    ]
    @ owner
    @ List.mapi
        (fun i part -> eval (Printf.sprintf "SET_VECTOR_ELT(list, %d, %s)" i (value_of part)))
        ps
    @ [ eval (Printf.sprintf "UNPROTECT(%d)" (1 + List.length owner + protected))
      ; C.Return (Some "list")
      ]
;;

let unprotect n = eval (Printf.sprintf "UNPROTECT(%d)" n)

let shim_bind (plan : Plan.result_plan) f =
  (match plan.handle with
   | Some _ ->
     [ eval "R_SetExternalPtrAddr(handle, out.ptr)"
     ; C.If ("out.ptr == NULL", [ C.Assign ("handle", "R_NilValue") ], [])
     ]
   | None -> [])
  @
  if plan.callback_result
  then
    [ C.Assign ("*xp_r_callback_result(handle, " ^ callback_tag (Function.ret f).ty ^ ")", "out")
    ; C.If ("out.fn == NULL", [ C.Assign ("handle", "R_NilValue") ], [])
    ]
  else []
;;

let shim_snapshot_result (plan : Plan.result_plan) =
  [ decl_sexp "result" "xp_r_new_snapshot(snapshot, out, release, fn)"
  ; unprotect (plan.callbacks + 1)
  ; C.Return (Some "result")
  ]
;;

let shim_holder_result (plan : Plan.result_plan) =
  [ unprotect (plan.callbacks + 1); C.Return (Some "handle") ]
;;

let shim_assembled_result (plan : Plan.result_plan) f =
  (if plan.callbacks > 0 && not (Plan.has_outputs f) then [ unprotect plan.callbacks ] else [])
  @ build_result
      f
      ~fn:"fn"
      ~handle:"handle"
      ~parent:"R_NilValue"
      ~var:(fun v -> v)
      ~protected:(plan.callbacks + if plan.holder then 1 else 0)
;;

let shim_deferred_result (plan : Plan.result_plan) f =
  let name = c_function f in
  let ps = Plan.parts f in
  let ret = Function.ret f in
  let ctx_type = "struct xp_r_call_" ^ name in
  let parent = if Plan.borrows_collection ret then "c->parent" else "R_NilValue" in
  let fields =
    [ "\tconst char *fn;" ]
    @ (if parent <> "R_NilValue" then [ "\tSEXP parent;" ] else [])
    @ List.concat_map
        (fun (part : Plan.part) ->
           if Plan.has_holder part.use.ty
           then [ "\tSEXP handle;" ]
           else [ Printf.sprintf "\t%s %s;" (Type.c_name part.use.ty) part.var ])
        ps
    @ if shared_parts f = [] then [] else [ "\txp_release *release;" ]
  in
  let thunk =
    [ C.Text (Printf.sprintf "%s {\n%s\n};\n" ctx_type (String.concat "\n" fields))
    ; C.Func
        { attrs = [ "static" ]
        ; ret = "SEXP"
        ; name = "xp_r_convert_" ^ name
        ; params = [ { C.ty = "void *"; name = "data" } ]
        ; body =
            [ C.decl ~init:(Printf.sprintf "(%s *)data" ctx_type) (ctx_type ^ " *") "c"
            ; C.decl ~init:"c->fn" "const char *" "fn"
            ; eval "(void)fn"
            ]
            @ build_result
                f
                ~fn:"fn"
                ~handle:"c->handle"
                ~parent
                ~var:(fun v -> "c->" ^ v)
                ~protected:0
        }
    ]
  in
  let convert = Printf.sprintf "xp_r_convert_then_release(xp_r_convert_%s, &ctx, &release)" name in
  let closing =
    [ C.decl ctx_type "ctx"; C.Assign ("ctx.fn", c_string (Naming.function_label f)) ]
    @ (if Plan.borrows_collection ret then [ C.Assign ("ctx.parent", keep_alive f) ] else [])
    @ (if shared_parts f = [] then [] else [ C.Assign ("ctx.release", "&release") ])
    @ List.concat_map
        (fun (part : Plan.part) ->
           if Plan.has_holder part.use.ty
           then [ C.Assign ("ctx.handle", "handle") ]
           else [ C.Assign ("ctx." ^ part.var, part.var) ])
        ps
    @
    if not plan.holder
    then
      (if plan.callbacks > 0 then [ unprotect plan.callbacks ] else [])
      @ [ C.Return (Some convert) ]
    else [ decl_sexp "result" convert; unprotect (plan.callbacks + 1); C.Return (Some "result") ]
  in
  thunk, closing
;;

(* A record of scalars, strings and enums makes one row of a data frame. *)
let table_fields element =
  match Kinds.kind element with
  | Struct s ->
    let fields = Struct.fields s in
    let flat (f : field) =
      match Kinds.kind f.ty with
      | Scalar _ | String | Enum _ -> true
      | _ -> false
    in
    if fields <> [] && List.for_all flat fields then Some fields else None
  | _ -> None
;;

let column_names fields =
  C.Raw
    [%string
      "static const char *const names[] = {%{String.concat \", \" (List.map (fun (f : field) -> \
       c_string f.name) fields)}};"]
;;

let target ~s3_class : (module Hooks.S) =
  (module struct
    let kind = Kinds.kind
    let supported ty = type_problem ty = None && Kinds.callback_inout ty = None
    let helper = helper
    let consumer = "R"
    let prefix = "xp_r_"
    let value_type = "SEXP"
    let attrs = [ "XP_R_UNUSED"; "static" ]
    let verdict_type = "xp_r_verdict"
    let raise_verdict = eval "xp_r_raise_verdict(fn, &verdict)"
    let result_error msg = eval [%string "xp_r_result_error(fn, %{c_string msg})"]

    let reject msg =
      C.Block [ eval [%string "xp_r_reject(verdict, arg, %{c_string msg})"]; C.Return (Some "0") ]
    ;;

    let wrong_kind expected =
      C.Block
        [ eval [%string "xp_r_not_kind(verdict, x, arg, %{c_string expected})"]
        ; C.Return (Some "0")
        ]
    ;;

    let penalize statements =
      [ C.Block
          ((C.decl ~init:"xp_r_cost_enter(verdict)" "const double" "outer" :: statements)
           @ [ eval "xp_r_cost_leave(verdict, outer, 1)" ])
      ]
    ;;

    let note_cost cost =
      if cost = 0 then [] else [ eval [%string "xp_r_note_cost(verdict, %{cost#Int})"] ]
    ;;

    let fail_unless condition = C.If ("!" ^ condition, [ C.Return (Some "0") ], [])

    module Scalar = struct
      let natives = natives
      let discriminant = "TYPEOF(x)"
      let single = fail_unless "xp_r_single(x, verdict, arg)"

      let represent d =
        let plan = R_marshal.result d in
        plan.native, plan.check
      ;;

      let boolean = "TRUE or FALSE"
    end

    module Enum = struct
      let table_type = "xp_r_enumerator"

      let read ~table ~count =
        [%string "xp_r_try_enum(x, %{table}, %{count#Int}, out, verdict, arg)"]
      ;;

      let write ~table ~count = [%string "xp_r_ret_enum(v, %{table}, %{count#Int}, fn)"]
    end

    module Aggregate = struct
      let check_list n = fail_unless [%string "xp_r_list(x, %{n#Int}, verdict, arg)"]

      let field name ~var =
        [ decl_sexp var "R_NilValue"
        ; fail_unless [%string "xp_r_try_field(x, %{c_string name}, &%{var}, verdict, arg)"]
        ]
      ;;

      let element_input i = [%string "VECTOR_ELT(x, %{i#Int})"]
      let path_storage = C.Raw "char label[256];"

      let field_path name =
        eval [%string "snprintf(label, sizeof label, \"%s$%s\", arg, %{c_string name})"]
      ;;

      let element_path i =
        eval [%string "snprintf(label, sizeof label, \"%s[[%d]]\", arg, %{i + 1#Int})"]
      ;;

      let record_begin names =
        let n = List.length names in
        let quoted = List.map c_string names @ if n = 0 then [ "NULL" ] else [] in
        [ C.Raw [%string "static const char *const names[] = {%{String.concat \", \" quoted}};"]
        ; decl_sexp "out" [%string "PROTECT(xp_r_alloc_list(%{n#Int}, names))"]
        ]
      ;;

      let tuple_end = [ eval "UNPROTECT(1)"; C.Return (Some "out") ]

      let record_end = function
        | None -> tuple_end
        | Some s ->
          (match s3_class s with
           | None -> tuple_end
           | Some cls ->
             [ decl_sexp "cls" [%string "PROTECT(Rf_mkString(%{c_string cls}))"]
             ; eval "Rf_setAttrib(out, R_ClassSymbol, cls)"
             ; eval "UNPROTECT(1)"
             ]
             @ tuple_end)
      ;;

      let record_extras ty s =
        match s3_class s with
        | None -> []
        | Some _ ->
          [ C.Func
              { attrs = [ "static" ]
              ; ret = "SEXP"
              ; name = struct_constructor ty
              ; params = [ { C.ty = "SEXP"; name = "x" } ]
              ; body =
                  [ C.decl ~init:(c_string (r_struct s)) "const char *" "fn"
                  ; C.decl ~init:(arg_call ty "x" "fn" "\"fields\"") (Type.c_name ty) "value"
                  ; C.Return (Some (ret_call ty "value" "fn"))
                  ]
              }
          ]
      ;;

      let tuple_begin n = [ decl_sexp "out" [%string "PROTECT(xp_r_alloc_list(%{n#Int}, NULL))"] ]
      let set_slot i value = eval [%string "SET_VECTOR_ELT(out, %{i#Int}, %{value})"]
      let absent = na_value

      let is_absent ty =
        if na_capable ty then "x == R_NilValue || xp_r_is_na_scalar(x)" else "x == R_NilValue"
      ;;
    end

    module Variant = struct
      let tagged ts = variant_problem ts <> None
      let class_id ty = Option.map class_name (class_of ty)

      let cases =
        [ "LGLSXP", Hooks.Prefer [ class_name Lgl ]
        ; "INTSXP", Prefer [ class_name Int; class_name Dbl ]
        ; "REALSXP", Prefer [ class_name Dbl; class_name Int ]
        ; "STRSXP", Prefer [ class_name Chr ]
        ; ( "VECSXP"
          , Split
              { (* A data frame has names but stands for a collection. *)
                test =
                  "!Rf_inherits(x, \"data.frame\") && Rf_getAttrib(x, R_NamesSymbol) != R_NilValue"
              ; yes = class_name List_struct
              ; no = class_name List_tuple
              } )
        ]
      ;;

      let none = "R_NilValue"
      let index_valid tag = [%string "TYPEOF(%{tag}) == INTSXP && XLENGTH(%{tag}) == 1"]
      let index_value tag = [%string "INTEGER(%{tag})[0]"]
      let box_index value = [%string "Rf_ScalarInteger(%{value})"]
    end

    module Handle = struct
      let read value ~var =
        [ C.decl "xp_handle" var
        ; fail_unless [%string "xp_r_try_handle(%{value}, &%{var}, verdict, arg)"]
        ]
      ;;

      let retain cls value =
        [%string
          "xp_r_retain_callback_handle(%{value}, &%{Class.type_symbol cls}, %{finalizer cls})"]
      ;;

      let collection_return ~name cls =
        let with_parent = "xp_r_ret_" ^ name ^ "_with_parent" in
        [ { C.attrs = [ "XP_R_UNUSED"; "static" ]
          ; ret = "SEXP"
          ; name = with_parent
          ; params =
              [ { C.ty = "xp_accessor"; name = "v" }
              ; { ty = "const char *"; name = "fn" }
              ; { ty = "SEXP"; name = "parent" }
              ; { ty = "int"; name = "read_only" }
              ]
          ; body =
              [ C.decl ~init:"xp_r_accessor_size(v, fn)" "size_t" "count"
              ; decl_sexp "result" "PROTECT(Rf_allocVector(VECSXP, xp_r_result_length(count, fn)))"
              ; C.For
                  { init = C.Decl { ty = "size_t"; name = "i"; init = Some "0" }
                  ; cond = "i < count"
                  ; step = "++i"
                  ; body =
                      [ decl_sexp
                          "handle"
                          [%string
                            "PROTECT(xp_r_prepare_handle(&%{Class.type_symbol cls}, parent, \
                             %{finalizer cls}))"]
                      ; C.If ("read_only", [ eval "xp_r_mark_read_only(handle)" ], [])
                      ; C.decl ~init:"{ NULL, NULL }" "xp_handle" "item"
                      ; eval "xp_r_accessor_get(v, i, &item, fn)"
                      ; C.If
                          ( "item.ptr != NULL"
                          , [ eval "R_SetExternalPtrAddr(handle, item.ptr)"
                            ; eval "SET_VECTOR_ELT(result, i, handle)"
                            ]
                          , [] )
                      ; eval "UNPROTECT(1)"
                      ]
                  }
              ; eval "UNPROTECT(1)"
              ; C.Return (Some "result")
              ]
          }
        ; { C.attrs = [ "XP_R_UNUSED"; "static" ]
          ; ret = "SEXP"
          ; name = "xp_r_ret_" ^ name
          ; params = [ { C.ty = "xp_accessor"; name = "v" }; { ty = "const char *"; name = "fn" } ]
          ; body = [ C.Return (Some [%string "%{with_parent}(v, fn, R_NilValue, 0)"]) ]
          }
        ]
      ;;
    end

    module Callback = struct
      let context = [ C.decl ~init:"(xp_r_callback_call *)data" "xp_r_callback_call *" "c" ]
      let args = "c->args"

      let begin_arguments n =
        decl_sexp "args" [%string "PROTECT(Rf_allocList(%{n#Int}))"]
        :: (if n > 0 then [ decl_sexp "node" "args" ] else [])
      ;;

      let push_argument ~last value =
        eval [%string "SETCAR(node, %{value})"]
        :: (if last then [] else [ C.Assign ("node", "CDR(node)") ])
      ;;

      let invoke =
        [ decl_sexp "call" "PROTECT(Rf_lcons(c->state->function, args))"
        ; decl_sexp "result" "PROTECT(Rf_eval(call, R_GlobalEnv))"
        ]
      ;;

      let check_results n =
        eval [%string "xp_r_check_list(result, %{n#Int}, \"callback\", \"result\")"]
      ;;

      let result = "result"
      let result_field name = [%string "xp_r_field(result, %{name}, \"callback\", \"result\")"]

      let reject ~arg msg =
        eval [%string "xp_r_argument_error(\"callback\", %{c_string arg}, %{c_string msg})"]
      ;;

      let read_handle value ~label =
        [%string "xp_r_arg_handle(%{value}, \"callback\", %{c_string label})"]
      ;;

      let retain_handle = Handle.retain
      let status = "c->status"
      let error = "c->error"
      let sink = "c->sink"
      let sink_context = "c->context"
      let finish = [ eval "UNPROTECT(3)"; C.Return (Some "R_NilValue") ]

      let body_func ~name body =
        { C.attrs = [ "static" ]
        ; ret = "SEXP"
        ; name
        ; params = [ { C.ty = "void *"; name = "data" } ]
        ; body
        }
      ;;

      let trampoline ~name ~body ~sink_required =
        { C.attrs = [ "XP_R_UNUSED"; "static" ]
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
                  (Some [%string "xp_r_call_callback(data, args, sink, context, error, %{body})"])
              ]
        }
      ;;

      let lookup ~invoke =
        [ C.decl
            ~init:[%string "xp_r_callback_result(handle, Rf_install(%{c_string invoke}))"]
            "xp_callback *"
            "callback"
        ]
      ;;

      let holder_for_updates names =
        [ C.Raw
            [%string
              "static const char *const names[] = { %{String.concat \", \" (List.map c_string \
               names)} };"]
        ; decl_sexp "holder" [%string "PROTECT(xp_r_alloc_list(%{List.length names#Int}, names))"]
        ]
      ;;

      let holder_single = [ decl_sexp "holder" "PROTECT(Rf_allocVector(VECSXP, 1))" ]

      let borrowed_context n =
        [ C.Raw
            [%string
              "SEXP parents[] = { %{String.concat \", \" (List.init n (Printf.sprintf \"arg%d\"))} \
               };"]
        ; C.Raw [%string "xp_r_borrowed_result result_context = { holder, parents, %{n#Int} };"]
        ]
      ;;

      let received ty = [%string "*(const %{Type.c_name ty} *)c->value"]

      let deliver ~slot value =
        eval [%string "SET_VECTOR_ELT((SEXP)c->context, %{slot#Int}, %{value})"]
      ;;

      let deliver_borrowed cls =
        [ C.decl ~init:"(xp_r_borrowed_result *)c->context" "xp_r_borrowed_result *" "result"
        ; C.decl
            ~init:"*(const xp_callback_borrowed *)c->value"
            "const xp_callback_borrowed"
            "value"
        ; C.If
            ( "value.parent >= result->nparents"
            , [ eval "xp_r_result_error(\"callback\", \"has an invalid result parent\")" ]
            , [] )
        ; eval
            [%string
              "SET_VECTOR_ELT(result->holder, 0, \
               xp_r_retain_callback_handle_with_parent(value.handle, &%{Class.type_symbol cls}, \
               %{finalizer cls}, result->parents[value.parent]))"]
        ]
      ;;

      let receive ~name stmts =
        [ { C.attrs = [ "static" ]
          ; ret = "SEXP"
          ; name = name ^ "_body"
          ; params = [ { C.ty = "void *"; name = "data" } ]
          ; body =
              (C.decl ~init:"(xp_r_callback_call *)data" "xp_r_callback_call *" "c" :: stmts)
              @ [ C.Return (Some "R_NilValue") ]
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
                     [%string "xp_r_receive_callback_result(context, value, error, %{name}_body)"])
              ]
          }
        ]
      ;;

      let enter_provider = []
      let leave_provider = []

      let settle =
        [ eval "xp_r_settle_callbacks(status, error)"
        ; C.If
            ("status != XP_OK", [ eval "xp_r_raise_export_error(\"callback\", status, error)" ], [])
        ]
      ;;

      let invoke_func ~name params body =
        { C.attrs = [ "static" ]; ret = "SEXP"; name; params; body }
      ;;

      let return_results ~updates ~unit_result =
        if updates
        then [ eval "UNPROTECT(1)"; C.Return (Some "holder") ]
        else if unit_result
        then [ C.Return (Some "R_NilValue") ]
        else
          [ decl_sexp "result" "VECTOR_ELT(holder, 0)"
          ; eval "UNPROTECT(1)"
          ; C.Return (Some "result")
          ]
      ;;
    end

    module Shim = struct
      let name = c_function
      let label = Naming.function_label

      let formals indices =
        List.map (fun i -> { C.ty = "SEXP"; name = Printf.sprintf "arg%d" i }) indices
      ;;

      let handle_argument i (pa : param) =
        [ C.decl
            ~init:[%string "xp_r_arg_handle(arg%{i#Int}, fn, %{c_string pa.name})"]
            "xp_handle"
            (Plan.input_var i)
        ]
      ;;

      let callback_argument i (pa : param) =
        [ decl_sexp
            [%string "callback%{i#Int}"]
            [%string
              "PROTECT(xp_r_prepare_callback_argument(arg%{i#Int}, fn, %{c_string pa.name}))"]
        ; C.decl
            ~init:
              [%string "xp_r_callback_argument(callback%{i#Int}, %{callback_trampoline pa.ty.ty})"]
            "xp_callback"
            (Plan.input_var i)
        ]
      ;;

      let array_argument i (pa : param) =
        [ C.Decl
            { ty = "xp_r_array_storage"
            ; name = [%string "metadata%{i#Int}"]
            ; init =
                Some (if pa.dir = In && not pa.ty.access.writable then "{0, 0, 1}" else "{0, 0, 0}")
            }
        ; C.decl
            ~init:
              [%string
                "xp_r_arg_%{helper pa.ty.ty}_with_storage(arg%{i#Int}, fn, %{c_string pa.name}, \
                 &metadata%{i#Int})"]
            "xp_array"
            (Plan.input_var i)
        ]
      ;;

      let before_call f =
        let ret = Function.ret f in
        (if snapshots f
         then [ decl_sexp "snapshot" [%string "PROTECT(xp_r_prepare_snapshot(%{keep_alive f}))"] ]
         else [])
        @ (match Kinds.kind ret.ty with
           | Handle c ->
             [ decl_sexp
                 "handle"
                 [%string
                   "PROTECT(xp_r_prepare_handle(&%{Class.type_symbol c}, %{keep_alive f}, \
                    %{finalizer c}))"]
             ]
             @ if ret.access.writable then [] else [ eval "xp_r_mark_read_only(handle)" ]
           | _ -> [])
        @
        if Plan.is_callback ret.ty
        then
          [ decl_sexp
              "handle"
              [%string "PROTECT(xp_r_prepare_callback_result(%{callback_tag ret.ty}))"]
          ]
        else []
      ;;

      let after_call ~has_callbacks f =
        List.filter_map
          (fun (i, (p : param)) ->
             if Plan.is_callback p.ty.ty
             then
               Some
                 (C.If
                    ( [%string "callback%{i#Int} != R_NilValue"]
                    , [ eval [%string "xp_r_finalize_callback_argument(callback%{i#Int})"] ]
                    , [] ))
             else None)
          (Plan.inputs f)
        @ (if has_callbacks then [ eval "xp_r_settle_callbacks(status, err)" ] else [])
        @ [ C.If ("status != XP_OK", [ eval "xp_r_raise_export_error(fn, status, err)" ], []) ]
      ;;

      let snapshot = snapshots
      let bind = shim_bind
      let snapshot_result = shim_snapshot_result
      let deferred_result = shim_deferred_result
      let holder_result = shim_holder_result
      let assembled_result = shim_assembled_result
    end

    module Collection = struct
      let index_type = "R_xlen_t"

      let vector_kind elem =
        match Kinds.kind elem with
        | Scalar d ->
          (match (R_marshal.result d).native with
           | M.Logical -> "LGLSXP"
           | Int32 -> "INTSXP"
           | Float64 -> "REALSXP")
        | String | Enum _ -> "STRSXP"
        | _ -> "VECSXP"
      ;;

      let length ~kind =
        [ C.decl ~init:"0" "R_xlen_t" "count"
        ; fail_unless [%string "xp_r_try_length(x, %{kind}, &count, verdict, arg)"]
        ]
      ;;

      let begin_matrix =
        [ fail_unless "xp_r_valid_rows(x, verdict, arg)"
        ; C.Assign ("x", "PROTECT(xp_r_matrix_rows(x))")
        ]
      ;;

      let end_matrix = [ eval "UNPROTECT(1)" ]
      let rows_to_matrix = C.Assign ("result", "xp_r_rows_matrix(result)")
      let extra_params = [ { C.ty = "xp_r_array_storage *"; name = "metadata" } ]

      let alloc ~c_type =
        [ C.decl
            ~init:[%string "count == 0 ? NULL : (%{c_type} *)R_alloc((size_t)count, sizeof(*data))"]
            (c_type ^ " *")
            "data"
        ]
      ;;

      let view d = if d = Gad.F64 then view_f64 else []

      let with_item ~kind ~index body =
        let item =
          if kind = "STRSXP"
          then [%string "PROTECT(Rf_ScalarString(STRING_PTR_RO(x)[%{index}]))"]
          else [%string "PROTECT(VECTOR_ELT(x, %{index}))"]
        in
        (decl_sexp "item" item :: body "item" ~cleanup:[ eval "UNPROTECT(1)" ])
        @ [ eval "UNPROTECT(1)" ]
      ;;

      let array_result ~dtype =
        [%string "xp_r_collection_array(data, (size_t)count, %{dtype}, metadata)"]
      ;;

      let accessor_result ~name =
        [%string
          "(xp_accessor){xp_r_collection_buffer(data, (size_t)count), xp_r_size_%{name}, \
           xp_r_get_%{name}, {NULL, NULL}}"]
      ;;

      let accessor_functions ~name ~element =
        [ { C.attrs = [ "static" ]
          ; ret = "xp_status"
          ; name = "xp_r_size_" ^ name
          ; params =
              [ { C.ty = "void *"; name = "ctx" }
              ; { ty = "size_t *"; name = "out" }
              ; { ty = "xp_error **"; name = "err" }
              ]
          ; body = [ C.Return (Some "xp_r_collection_size(ctx, out, err)") ]
          }
        ; { C.attrs = [ "static" ]
          ; ret = "xp_status"
          ; name = "xp_r_get_" ^ name
          ; params =
              [ { C.ty = "void *"; name = "ctx" }
              ; { ty = "size_t"; name = "i" }
              ; { ty = "void *"; name = "out" }
              ; { ty = "xp_error **"; name = "err" }
              ]
          ; body =
              [ C.Return
                  (Some [%string "xp_r_collection_get(ctx, i, out, err, sizeof(%{element}))"])
              ]
          }
        ]
      ;;

      let size ~accessor ~dtype =
        if accessor
        then "xp_r_accessor_size(v, fn)"
        else [%string "xp_r_array_size(v, %{dtype}, fn)"]
      ;;

      let alloc_result ~kind =
        [ decl_sexp
            "result"
            [%string "PROTECT(Rf_allocVector(%{kind}, xp_r_result_length(count, fn)))"]
        ]
      ;;

      let storage (n : Hooks.native) =
        let accessor =
          match n.native with
          | M.Logical -> "LOGICAL"
          | Int32 -> "INTEGER"
          | Float64 -> "REAL"
        in
        C.decl ~init:(accessor ^ "(result)") (n.element_type ^ " *") "output"
      ;;

      let dense_copy =
        [ C.If
            ( "xp_r_copy_dense_array(v, output, sizeof(*output))"
            , [ eval "UNPROTECT(1)"; C.Return (Some "result") ]
            , [] )
        ]
      ;;

      let get ~accessor ~element:_ =
        if accessor
        then [ eval "xp_r_accessor_get(v, i, &item, fn)" ]
        else [ eval "xp_r_array_get(v, i, &item, sizeof(item), fn)" ]
      ;;

      let set_string e =
        [ decl_sexp "value" [%string "PROTECT(%{e})"]
        ; eval "SET_STRING_ELT(result, i, STRING_ELT(value, 0))"
        ; eval "UNPROTECT(1)"
        ]
      ;;

      let set_item e = eval [%string "SET_VECTOR_ELT(result, i, %{e})"]
      let finish = [ eval "UNPROTECT(1)"; C.Return (Some "result") ]

      let table_input ~element ~column ~ready ~finish =
        let read (f : field) =
          let convert =
            match Kinds.kind f.ty with
            | String | Enum _ ->
              let release = [ eval "UNPROTECT(1)" ] in
              [ decl_sexp "x" "PROTECT(xp_r_column_text(column))" ]
              @ [ C.If
                    ( "!xp_r_try_length(x, STRSXP, &count, verdict, arg)"
                    , release @ [ C.Return (Some "0") ]
                    , [] )
                ]
              @ column f.ty ~into:("data[i]." ^ f.name) ~cleanup:release
              @ release
            | _ ->
              [ decl_sexp "x" "column"; fail_unless "xp_r_column_plain(x, verdict, arg)" ]
              @ column f.ty ~into:("data[i]." ^ f.name) ~cleanup:[]
          in
          C.Block
            [ C.Raw "char path[256];"
            ; eval [%string "snprintf(path, sizeof path, \"%s$%s\", arg, %{c_string f.name})"]
            ; decl_sexp "column" "R_NilValue"
            ; fail_unless [%string "xp_r_try_field(x, %{c_string f.name}, &column, verdict, arg)"]
            ; C.Block (C.decl ~init:"path" "const char *" "arg" :: convert)
            ]
        in
        match table_fields element with
        | None -> []
        | Some fields ->
          let width = List.length fields in
          [ C.If
              ( "Rf_inherits(x, \"data.frame\")"
              , [ column_names fields
                ; C.decl ~init:"0" "R_xlen_t" "count"
                ; fail_unless
                    [%string "xp_r_try_table(x, names, %{width#Int}, &count, verdict, arg)"]
                ]
                @ ready
                @ List.map read fields
                @ finish
              , [] )
          ]
      ;;

      let table_output ~element ~size ~get ~scalar =
        let column i (f : field) =
          let name = [%string "column%{i#Int}"] in
          let vector = [%string "VECTOR_ELT(result, %{i#Int})"] in
          match Kinds.kind f.ty with
          | Scalar d ->
            let kind, c_type, access =
              match (R_marshal.result d).native with
              | M.Logical -> "LGLSXP", "int", "LOGICAL"
              | Int32 -> "INTSXP", "int", "INTEGER"
              | Float64 -> "REALSXP", "double", "REAL"
            in
            ( kind
            , C.decl ~init:[%string "%{access}(%{vector})"] (c_type ^ " *") name
            , scalar d ~value:("item." ^ f.name) ~into:(name ^ "[i]") )
          | _ ->
            let value = ret_call f.ty ("item." ^ f.name) "fn" in
            ( "STRSXP"
            , decl_sexp name vector
            , [ eval [%string "SET_STRING_ELT(%{name}, i, STRING_ELT(%{value}, 0))"] ] )
        in
        Option.map
          (fun fields ->
             let columns = List.mapi column fields in
             let kinds = String.concat ", " (List.map (fun (kind, _, _) -> kind) columns) in
             let width = List.length fields in
             [ C.decl ~init:size "size_t" "count"
             ; column_names fields
             ; C.Raw [%string "static const int kinds[] = {%{kinds}};"]
             ; decl_sexp
                 "result"
                 [%string "PROTECT(xp_r_alloc_table(count, %{width#Int}, names, kinds, fn))"]
             ]
             @ List.map (fun (_, declare, _) -> declare) columns
             @ [ C.For
                   { init = C.Decl { ty = "size_t"; name = "i"; init = Some "0" }
                   ; cond = "i < count"
                   ; step = "++i"
                   ; body =
                       (C.decl (Type.c_name element) "item" :: get)
                       @ List.concat_map (fun (_, _, store) -> store) columns
                   }
               ; eval "UNPROTECT(1)"
               ; C.Return (Some "result")
               ])
          (table_fields element)
      ;;
    end
  end)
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
      { decl = [%string "static const xp_r_distance %{routine}_derived[]"]
      ; entries =
          List.map
            (fun (c, distance) -> [%string "{&%{Class.type_symbol c}, %{distance#Int}}"])
            derived
          @ [ "{NULL, 0}" ]
      }
  ; C.Func
      { attrs = []
      ; ret = "SEXP"
      ; name = routine
      ; params = [ { C.ty = "SEXP"; name = "x" } ]
      ; body = [ C.Return (Some [%string "xp_r_score_handle(x, %{routine}_derived)"]) ]
      }
  ]
;;

let score_entry ty routine =
  [ C.Func
      { attrs = []
      ; ret = "SEXP"
      ; name = routine
      ; params = [ { C.ty = "SEXP"; name = "x" } ]
      ; body =
          [ C.decl (Type.c_name ty) "v"
          ; C.Decl { ty = "xp_r_verdict"; name = "verdict"; init = Some "{ 0 }" }
          ; C.Return
              (Some
                 [%string
                   "Rf_ScalarReal(xp_r_try_arg_%{helper ty}(x, &v, &verdict, \"argument\") ? \
                    verdict.cost : R_PosInf)"])
          ]
      }
  ]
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

let emit b ~s3_class ~classes types =
  let tgt = target ~s3_class in
  let leaf b ty =
    match Kinds.kind ty with
    | Callback (ret, args) ->
      Buffer.add_string b (C.print (Callback.emit tgt ty ~ret ~args));
      Buffer.add_string b "\n"
    | _ -> ()
  in
  Derive.emit tgt b ~leaf types;
  score_entries b ~classes types
;;
