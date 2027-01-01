open Base_quickcheck
module G = Generator
module Derive = Xport_backend_common.Derive
module Kinds = Xport_backend_common.Kinds
open G.Let_syntax
module Hooks = Xport_backend_common.Hooks
module C = Lang.C

let toy_native : Hooks.native =
  { native = Gad.Marshal.Float64
  ; tag = "TAG"
  ; load = C.Raw "double v = load(x);"
  ; is_na = "na(v)"
  ; is_element_na = "na(v)"
  ; element_type = "double"
  ; each = (fun body -> body "at(x, i)")
  ; store = (fun v -> v)
  ; box = (fun v -> "box(" ^ v ^ ")")
  }
;;

let eval text = C.Eval text

module Toy : Hooks.S = struct
  let kind = Kinds.kind
  let supported _ = true
  let helper ty = Gad.Type.c_name ty
  let consumer = "Toy"
  let prefix = "t_"
  let value_type = "X"
  let attrs = [ "static" ]
  let verdict_type = "verdict"
  let raise_verdict = eval "raise()"
  let reject msg = C.Block [ eval ("bad(" ^ C.string msg ^ ")"); C.Return (Some "0") ]
  let result_error msg = eval ("worse(" ^ C.string msg ^ ")")

  let wrong_kind expected =
    C.Block [ eval ("wrong(" ^ C.string expected ^ ")"); C.Return (Some "0") ]
  ;;

  let penalize statements = statements
  let note_cost _ = []

  module Scalar = struct
    let natives = [ toy_native ]
    let discriminant = "tag(x)"
    let single = C.If ("!single(x)", [ C.Return (Some "0") ], [])
    let represent _ = Gad.Marshal.Float64, None
    let boolean = "a flag"
  end

  module Enum = struct
    let table_type = "entry"
    let read ~table ~count = Printf.sprintf "read(%s, %d)" table count
    let write ~table ~count = Printf.sprintf "write(%s, %d)" table count
  end

  module Aggregate = struct
    let check_list n = eval (Printf.sprintf "check(%d)" n)
    let field name ~var = [ C.decl ~init:(Printf.sprintf "field(x, %s)" (C.string name)) "X" var ]
    let element_input i = Printf.sprintf "item(x, %d)" i
    let path_storage = C.Raw "path label;"
    let field_path name = C.Assign ("label", Printf.sprintf "field_path(%s)" (C.string name))
    let element_path i = C.Assign ("label", Printf.sprintf "item_path(%d)" i)
    let record_begin names = [ eval (Printf.sprintf "record(%d)" (List.length names)) ]
    let record_end _ = [ eval "done" ]
    let record_extras _ _ = []
    let tuple_begin n = [ eval (Printf.sprintf "tuple(%d)" n) ]
    let tuple_end = [ eval "done" ]
    let set_slot i value = eval (Printf.sprintf "slot(%d, %s)" i value)
    let absent _ = "NONE"
    let is_absent _ = "x == NONE"
  end

  module Variant = struct
    let tagged _ = false
    let cases = []
    let class_id _ = None
    let none = "NONE"
    let index_valid _ = "1"
    let index_value _ = "0"
    let box_index e = e
  end

  module Handle = struct
    let read value ~var = [ C.decl ~init:("handle(" ^ value ^ ")") "xp_handle" var ]
    let retain _ value = "retain(" ^ value ^ ")"
    let collection_return ~name:_ _ = []
  end

  module Callback = struct
    let context = []
    let args = "args"
    let begin_arguments _ = []
    let push_argument ~last:_ _ = []
    let invoke = []
    let check_results _ = eval "check()"
    let result = "result"
    let result_field name = "field(" ^ name ^ ")"
    let reject ~arg:_ msg = eval ("reject(" ^ C.string msg ^ ")")
    let read_handle value ~label:_ = "handle(" ^ value ^ ")"
    let retain_handle _ value = "retain(" ^ value ^ ")"
    let status = "status"
    let error = "error"
    let sink = "sink"
    let sink_context = "context"
    let finish = []
    let body_func ~name body = { C.attrs = []; ret = "X"; name; params = []; body }

    let trampoline ~name ~body:_ ~sink_required =
      { C.attrs = []
      ; ret = "X"
      ; name = (if sink_required then name ^ "_with_sink" else name)
      ; params = []
      ; body = []
      }
    ;;

    let lookup ~invoke:_ = []
    let holder_for_updates _ = []
    let holder_single = []
    let borrowed_context _ = []
    let received _ = "received"
    let deliver ~slot:_ _ = eval "deliver()"
    let deliver_borrowed _ = []
    let receive ~name stmts = [ { C.attrs = []; ret = "X"; name; params = []; body = stmts } ]
    let settle = []
    let enter_provider = []
    let leave_provider = []
    let invoke_func ~name params body = { C.attrs = []; ret = "X"; name; params; body }
    let return_results ~updates:_ ~unit_result:_ = []
  end

  module Shim = struct
    let name = Gad.Function.name
    let label = Gad.Function.name

    let formals indices =
      List.map (fun i -> { C.ty = "X"; name = Printf.sprintf "arg%d" i }) indices
    ;;

    let handle_argument _ _ = []
    let callback_argument _ _ = []
    let array_argument _ _ = []
    let before_call _ = []
    let after_call ~has_callbacks:_ _ = []
    let snapshot _ = false
    let bind _ _ = []
    let snapshot_result _ = []
    let deferred_result _ _ = [], [ C.Return (Some "deferred") ]
    let holder_result _ = []
    let assembled_result _ _ = [ C.Return (Some "done") ]
  end

  module Collection = struct
    let index_type = "long"
    let vector_kind _ = "KIND"
    let length ~kind:_ = []
    let begin_matrix = []
    let end_matrix = []
    let rows_to_matrix = eval "rows()"
    let extra_params = []
    let alloc ~c_type:_ = []
    let view _ = []
    let with_item ~kind:_ ~index:_ body = body "item" ~cleanup:[]
    let array_result ~dtype:_ = "array"
    let accessor_result ~name:_ = "accessor"
    let accessor_functions ~name:_ ~element:_ = []
    let size ~accessor:_ ~dtype:_ = "size"
    let alloc_result ~kind:_ = []
    let storage _ = eval "storage()"
    let dense_copy = []
    let get ~accessor:_ ~element:_ = []
    let set_string _ = []
    let set_item _ = eval "set()"
    let finish = []
    let table_input ~element:_ ~column:_ ~ready:_ ~finish:_ = []
    let table_output ~element:_ ~size:_ ~get:_ ~scalar:_ = None
  end
end

let derive ?(supported = fun _ -> true) ty =
  let enabled = supported in
  let target =
    (module struct
      include Toy

      let supported = enabled
    end : Hooks.S)
  in
  let b = Buffer.create 256 in
  let leaves = ref 0 in
  Derive.emit target b ~leaf:(fun _ _ -> incr leaves) (Fixture.types_of ty);
  Buffer.contents b, !leaves
;;

let count text needle =
  let n = String.length needle in
  let rec go i total =
    if i + n > String.length text
    then total
    else if String.sub text i n = needle
    then go (i + n) (total + 1)
    else go (i + 1) total
  in
  go 0 0
;;

let index text needle =
  let n = String.length needle in
  let rec go i =
    if i + n > String.length text
    then failwith ("missing " ^ needle)
    else if String.sub text i n = needle
    then i
    else go (i + 1)
  in
  go 0
;;

let%test_unit "struct member order" =
  let text, _ = derive (Struct ("P", [ "x", Scalar F64; "y", Scalar F64 ])) in
  assert (index text "memset" < index text "check(2);");
  assert (index text "check(2);" < index text "field(x, \"x\")");
  assert (index text "field(x, \"x\")" < index text "field(x, \"y\")");
  assert (index text "slot(0," < index text "slot(1,");
  assert (index text "record(2);" < index text "slot(0,")
;;

let%test_unit "optional absence test" =
  let text, _ = derive (Optional (Scalar I32)) in
  assert (index text "if (x == NONE)" < index text "v.has_value = 1;");
  assert (index text "v.has_value = 1;" < index text "&v.value");
  assert (index text "if (!v.has_value)" < index text "return t_ret_int32_t(v.value, fn)")
;;

let%test_unit "empty tuples" =
  let text, _ = derive (Tuple []) in
  assert (count text "slot(" = 0);
  assert (count text "(void)v;" = 1 && count text "(void)fn;" = 1);
  let text, _ = derive (Tuple [ Scalar I32 ]) in
  assert (count text "(void)v;" = 0)
;;

let%test_unit "member counts" =
  Qc.run (G.int_inclusive 0 6) ~f:(fun n ->
    let members = List.init n (fun _ -> Gad.Build.Scalar F64) in
    let named = List.mapi (fun i t -> Printf.sprintf "f%d" i, t) members in
    let check text =
      if count text "slot(" <> n then failwith "slot count";
      if count text "memset" <> 1 then failwith "memset count"
    in
    check (fst (derive (Struct ("S", named))));
    check (fst (derive (Tuple members))))
;;

let%test_unit "unsupported types" =
  let text, leaves = derive ~supported:(fun _ -> false) (Struct ("S", [ "a", Scalar F64 ])) in
  assert (text = "" && leaves = 0)
;;

let%test_unit "kinds it does not derive go to the leaf" =
  let _, leaves = derive (Callback (Unit, [])) in
  assert (leaves > 0)
;;

let%test_unit "member helpers" =
  let kinds =
    G.of_list
      [ Gad.Build.Scalar Gad.I8
      ; Str
      ; Optional (Scalar F32)
      ; Tuple [ Scalar Bool ]
      ; Enum ("E", [ "A", 0 ])
      ]
  in
  Qc.run
    (let%bind n = G.int_inclusive 1 4 in
     G.list_with_length ~length:n kinds)
    ~f:(fun members ->
      let text, _ = derive (Tuple members) in
      let converted = count text "t_try_arg_" in
      if converted < List.length members then failwith "a member was not converted")
;;
