open Gad
module C = Xport_lang.C

let emit target ~has_callbacks f =
  let (module T : Hooks.S) = target in
  let inputs = Call_plan.inputs f in
  let argument (i, (pa : param)) =
    if Call_plan.is_handle pa.ty.ty
    then T.Shim.handle_argument i pa
    else (
      match Kinds.kind pa.ty.ty with
      | Callback _ -> T.Shim.callback_argument i pa
      | Array _ -> T.Shim.array_argument i pa
      | _ ->
        [ C.decl
            ~init:
              (Derive.arg_call
                 target
                 pa.ty.ty
                 ~value:(Printf.sprintf "arg%d" i)
                 ~path:(C.string pa.name))
            (Type.c_name pa.ty.ty)
            (Call_plan.input_var i)
        ])
  in
  let outputs =
    List.concat_map
      (fun (part : Call_plan.part) ->
         [ C.decl (Type.c_name part.use.ty) part.var
         ; C.Raw (Printf.sprintf "memset(&%s, 0, sizeof %s);" part.var part.var)
         ])
      (Call_plan.parts f)
  in
  let plan = Call_plan.result_plan ~snapshot:(T.Shim.snapshot f) f in
  let items, finish =
    match plan.kind with
    | Snapshot -> [], T.Shim.snapshot_result plan
    | Deferred -> T.Shim.deferred_result plan f
    | Holder -> [], T.Shim.holder_result plan
    | Assembled -> [], T.Shim.assembled_result plan f
  in
  let closing = T.Shim.bind plan f @ finish in
  items
  @ [ C.Func
        { attrs = []
        ; ret = T.value_type
        ; name = T.Shim.name f
        ; params = T.Shim.formals (List.map fst inputs)
        ; body =
            (C.decl ~init:(C.string (T.Shim.label f)) "const char *" "fn"
             :: List.concat_map argument inputs)
            @ outputs
            @ (if Call_plan.boxed f
               then
                 [ C.Decl
                     { ty = "xp_release"
                     ; name = Call_plan.release_var
                     ; init = Some "{ NULL, NULL }"
                     }
                 ]
               else [])
            @ T.Shim.before_call f
            @ [ C.decl ~init:"NULL" "xp_error *" Call_plan.error_var
              ; C.decl ~init:(Call_plan.export_call f) "xp_status" "status"
              ]
            @ T.Shim.after_call ~has_callbacks f
            @ closing
        }
    ]
;;
