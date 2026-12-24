open Gad
module C = Xport_lang.C

type argument =
  | Plain of Type.t
  | Retained of Class.t
  | Writable of Type.t

type result =
  | Nothing
  | Value of Type.t
  | Handle_result of Class.t
  | Borrowed_result of Class.t

let classify t =
  match Kinds.kind t with
  | Handle cls -> Retained cls
  | _ ->
    (match Kinds.callback_inout t with
     | Some child -> Writable child
     | None -> Plain t)
;;

let result_of ret =
  match Kinds.kind ret with
  | Unit -> Nothing
  | Handle cls ->
    if Type.c_name ret = "xp_callback_borrowed" then Borrowed_result cls else Handle_result cls
  | _ -> Value ret
;;

let update_name i = "arg" ^ string_of_int (i + 1)

let emit target ty ~ret ~args =
  let (module T : Hooks.S) = target in
  let name = T.helper ty in
  let arguments = List.map classify args in
  let result = result_of ret in
  let unit_result = result = Nothing in
  let updates =
    List.concat
      (List.mapi
         (fun i a ->
            match a with
            | Writable child -> [ i, child ]
            | _ -> [])
         arguments)
  in
  let output_names =
    (if unit_result then [] else [ "result" ]) @ List.map (fun (i, _) -> update_name i) updates
  in
  let body_name = T.prefix ^ "callback_body_" ^ name in
  let nargs = List.length args in
  let arg_at i t = Printf.sprintf "*(const %s *)%s[%d]" (Type.c_name t) T.Callback.args i in
  let arg_call' t value label =
    Derive.arg_call ~fn:(C.string "callback") target t ~value ~path:(C.string label)
  in
  let ret_call' t value = Derive.ret_call ~fn:(C.string "callback") target t ~value in
  let converted =
    List.concat
      (List.mapi
         (fun i (t, a) ->
            let last = i + 1 = nargs in
            match a with
            | Retained cls ->
              T.Callback.push_argument ~last (T.Callback.retain_handle cls (arg_at i t))
            | Plain t -> T.Callback.push_argument ~last (ret_call' t (arg_at i t))
            | Writable child ->
              let descriptor = Printf.sprintf "inout%d" i in
              [ C.decl
                  ~init:(Printf.sprintf "(const xp_callback_inout *)%s[%d]" T.Callback.args i)
                  "const xp_callback_inout *"
                  descriptor
              ; C.If
                  ( Printf.sprintf "!%s->value || !%s->write" descriptor descriptor
                  , [ T.Callback.reject ~arg:(update_name i) "invalid writable reference" ]
                  , [] )
              ]
              @ T.Callback.push_argument
                  ~last
                  (ret_call'
                     child
                     (Printf.sprintf "*(const %s *)%s->value" (Type.c_name child) descriptor)))
         (List.combine args arguments))
  in
  let updated =
    List.concat_map
      (fun (i, child) ->
         let label = update_name i in
         [ C.decl
             ~init:(arg_call' child (T.Callback.result_field (C.string label)) label)
             (Type.c_name child)
             (Printf.sprintf "updated%d" i)
         ])
      updates
  in
  let deliver_result =
    let value_of read_fields =
      if updates = [] then T.Callback.result else T.Callback.result_field read_fields
    in
    let read = T.Callback.read_handle (value_of (C.string "result")) ~label:"result" in
    let initial =
      match result with
      | Nothing -> None
      | Borrowed_result _ -> Some (Printf.sprintf "{ { %s, 0, NULL }, 0 }" read)
      | Handle_result _ -> Some (Printf.sprintf "{ %s, 0, NULL }" read)
      | Value t -> Some (arg_call' t (value_of (C.string "result")) "result")
    in
    match initial with
    | None -> [ C.Eval (Printf.sprintf "(void)%s" T.Callback.result) ]
    | Some init ->
      [ C.decl ~init (Type.c_name ret) "value"
      ; C.Assign
          ( T.Callback.status
          , Printf.sprintf
              "%s(%s, &value, %s)"
              T.Callback.sink
              T.Callback.sink_context
              T.Callback.error )
      ]
  in
  let write_back =
    List.map
      (fun (i, _) ->
         C.If
           ( Printf.sprintf "%s == XP_OK" T.Callback.status
           , [ C.Assign
                 ( T.Callback.status
                 , Printf.sprintf
                     "inout%d->write(inout%d->context, &updated%d, %s)"
                     i
                     i
                     i
                     T.Callback.error )
             ]
           , [] ))
      updates
  in
  let body =
    T.Callback.body_func
      ~name:body_name
      (T.Callback.context
       @ T.Callback.begin_arguments nargs
       @ converted
       @ T.Callback.invoke
       @ (if updates = [] then [] else [ T.Callback.check_results (List.length output_names) ])
       @ updated
       @ deliver_result
       @ write_back
       @ T.Callback.finish)
  in
  let trampoline_name = T.prefix ^ "trampoline_" ^ name in
  let trampoline =
    T.Callback.trampoline ~name:trampoline_name ~body:body_name ~sink_required:(not unit_result)
  in
  let receive_name = T.prefix ^ "receive_" ^ name in
  let receive_result =
    match result with
    | Nothing -> []
    | Borrowed_result cls -> T.Callback.receive ~name:receive_name (T.Callback.deliver_borrowed cls)
    | Handle_result cls ->
      T.Callback.receive
        ~name:receive_name
        [ T.Callback.deliver ~slot:0 (T.Callback.retain_handle cls (T.Callback.received ret)) ]
    | Value t ->
      T.Callback.receive
        ~name:receive_name
        [ T.Callback.deliver ~slot:0 (ret_call' t (T.Callback.received t)) ]
  in
  let write_name i = Printf.sprintf "%s_write_%d" name i in
  let receive_updates =
    List.concat
      (List.mapi
         (fun position (i, child) ->
            T.Callback.receive
              ~name:(write_name i)
              [ T.Callback.deliver
                  ~slot:((if unit_result then 0 else 1) + position)
                  (ret_call' child (T.Callback.received child))
              ])
         updates)
  in
  let invoke_name = T.prefix ^ "invoke_" ^ name in
  let params =
    { C.ty = T.value_type; name = "handle" }
    :: List.init nargs (fun i -> { C.ty = T.value_type; name = Printf.sprintf "arg%d" i })
  in
  let borrowed =
    match result with
    | Borrowed_result _ -> true
    | _ -> false
  in
  let values =
    List.concat
      (List.mapi
         (fun i (t, a) ->
            let actual = Printf.sprintf "arg%d" i in
            let label = update_name i in
            let init =
              match a with
              | Retained _ ->
                [], Printf.sprintf "{ %s, 0, NULL }" (T.Callback.read_handle actual ~label)
              | Plain t -> [], arg_call' t actual (C.string label)
              | Writable child ->
                ( [ C.decl
                      ~init:(arg_call' child actual (C.string label))
                      (Type.c_name child)
                      (Printf.sprintf "initial%d" i)
                  ]
                , Printf.sprintf "{ &initial%d, holder, %s }" i (write_name i) )
            in
            fst init @ [ C.decl ~init:(snd init) (Type.c_name t) (Printf.sprintf "value%d" i) ])
         (List.combine args arguments))
  in
  let invocation =
    T.Callback.lookup ~invoke:invoke_name
    @ (if updates <> [] then T.Callback.holder_for_updates output_names else [])
    @ values
    @ (if nargs > 0
       then
         [ C.decl
             ~init:
               (Printf.sprintf
                  "{ %s }"
                  (String.concat ", " (List.init nargs (Printf.sprintf "&value%d"))))
             "const void *"
             "args[]"
         ]
       else [])
    @ (if (not unit_result) && updates = [] then T.Callback.holder_single else [])
    @ (if borrowed then T.Callback.borrowed_context nargs else [])
    @ [ C.decl ~init:"NULL" "xp_error *" "error" ]
    @ T.Callback.enter_provider
    @ [ C.decl
          ~init:
            (Printf.sprintf
               "callback->fn(callback->userdata, %s, %s, %s, &error)"
               (if nargs = 0 then "NULL" else "args")
               (if unit_result then "NULL" else receive_name)
               (if unit_result then "NULL" else if borrowed then "&result_context" else "holder"))
          "xp_status"
          "status"
      ]
    @ T.Callback.leave_provider
    @ T.Callback.settle
    @ T.Callback.return_results ~updates:(updates <> []) ~unit_result
  in
  List.map (fun f -> C.Func f) [ body ]
  @ [ C.Func trampoline ]
  @ List.map (fun f -> C.Func f) (receive_result @ receive_updates)
  @ [ C.Func (T.Callback.invoke_func ~name:invoke_name params invocation) ]
;;
