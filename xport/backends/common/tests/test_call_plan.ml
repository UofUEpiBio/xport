open Base_quickcheck
module G = Generator
module Plan = Xport_backend_common.Call_plan

let by_name f = Fixture.function_of "f" [ f ]

let position text needle =
  let n = String.length needle in
  let rec go i =
    if i + n > String.length text
    then max_int
    else if String.sub text i n = needle
    then i
    else go (i + 1)
  in
  go 0
;;

let%test_unit "shim call argument order" =
  let open Gad.Build in
  let call f = Plan.export_call (by_name f) in
  let plain = call (fn "f" ~ret:(Scalar F64) [ param "a" (Scalar F64); param "b" (Scalar F64) ]) in
  assert (position plain "v0" < position plain "v1");
  assert (position plain "v1" < position plain "&out");
  assert (position plain "&release" = max_int);
  assert (position plain "&out" < position plain "&err");
  let boxed = call (fn "f" ~ret:Str [ param "n" (Scalar I32) ~dir:InOut ]) in
  assert (position boxed "v0" < position boxed "&out,");
  assert (position boxed "&out," < position boxed "&out0");
  assert (position boxed "&out0" < position boxed "&release");
  assert (position boxed "&release" < position boxed "&err");
  let outputs_only = call (fn "f" [ param "out" Str ~dir:Out ]) in
  assert (position outputs_only "v0" = max_int);
  assert (position outputs_only "&out0" < position outputs_only "&release");
  assert (position (call (fn "f" [])) "&err" < max_int)
;;

let%test_unit "shim call argument count" =
  let open Gad.Build in
  let direction = G.of_list [ Gad.In; Out; InOut ] in
  let value = G.of_list [ Scalar Gad.I32; Str; Optional (Scalar F64) ] in
  Qc.run
    (G.both (G.list (G.both direction value)) value)
    ~f:(fun (params, ret) ->
      let params = List.mapi (fun i (dir, ty) -> param ~dir (Printf.sprintf "p%d" i) ty) params in
      let f = by_name (fn "f" ~ret params) in
      let call = Plan.export_call f in
      let arguments =
        let inside =
          String.sub
            call
            (String.index call '(' + 1)
            (String.length call - String.index call '(' - 2)
        in
        List.length (String.split_on_char ',' inside)
      in
      let inputs = List.length (Plan.inputs f)
      and outputs = List.length (Plan.parts f) in
      let expected = inputs + outputs + (if Plan.boxed f then 1 else 0) + 1 in
      if arguments <> expected then failwith (Printf.sprintf "%s: %d vs %d" call arguments expected))
;;

let%test_unit "receivers" =
  let open Gad.Build in
  let c = { (cls "C") with ctors = [ fn "new" [] ]; methods = [ fn "m" [], true ] } in
  let g = Fixture.graph ~classes:[ c ] [ fn "free" [] ] in
  let api = Gad.Graph.root g in
  List.iter (fun f -> assert (not (Plan.has_receiver f))) (Gad.Api.functions api);
  let cls = List.hd (Gad.Api.classes api) in
  List.iter (fun f -> assert (Plan.has_receiver f)) (Gad.Class.methods cls);
  List.iter (fun f -> assert (not (Plan.has_receiver f))) (Gad.Class.ctors cls)
;;

let%test_unit "result plan" =
  let open Gad.Build in
  let kind ?(snapshot = false) f = (Plan.result_plan ~snapshot (by_name f)).kind in
  assert (kind (fn "f" ~ret:(Scalar F64) []) = Plan.Assembled);
  assert (kind (fn "f" ~ret:Str []) = Plan.Deferred);
  assert (kind (fn "f" [ param "out" Str ~dir:Out ]) = Plan.Deferred);
  assert (kind ~snapshot:true (fn "f" ~ret:Str []) = Plan.Snapshot);
  let c = { (cls "C") with ctors = [ fn "new" [] ] } in
  let g = Fixture.graph ~classes:[ c ] [ fn "make" ~ret:(Handle "C") [] ] in
  let make = List.hd (Gad.Api.functions (Gad.Graph.root g)) in
  let plan = Plan.result_plan ~snapshot:false make in
  assert (plan.kind = Plan.Holder && plan.holder && plan.handle <> None)
;;

let%test_unit "callback arguments are counted" =
  Qc.run (G.int_inclusive 0 4) ~f:(fun n ->
    let open Gad.Build in
    let params =
      List.init n (fun i -> param (Printf.sprintf "p%d" i) (Callback (Unit, [ Scalar I32 ])))
      @ [ param "x" (Scalar I32) ]
    in
    let plan = Plan.result_plan ~snapshot:false (by_name (fn "f" params)) in
    if plan.callbacks <> n then failwith "callback count")
;;
