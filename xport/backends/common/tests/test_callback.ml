open Base_quickcheck
module G = Generator
module C = Xport_lang.C
module Callback = Xport_backend_common.Callback
module Kinds = Xport_backend_common.Kinds

let emit ret args =
  let ty = Gad.Build.Callback (ret, args) in
  let callback =
    List.find
      (fun t ->
         match Gad.Type.kind t with
         | Callback _ -> true
         | _ -> false)
      (Fixture.types_of ty)
  in
  match Kinds.kind callback with
  | Callback (r, a) -> Callback.emit (module Test_derive.Toy) callback ~ret:r ~args:a
  | _ -> failwith "not a callback"
;;

let names items =
  List.filter_map
    (function
      | C.Func f -> Some f.name
      | _ -> None)
    items
;;

let%test_unit "callback without a result" =
  match names (emit Gad.Build.Unit [ Scalar I32 ]) with
  | [ body; trampoline; invoke ] ->
    assert (String.starts_with ~prefix:"t_callback_body_" body);
    assert (String.starts_with ~prefix:"t_trampoline_" trampoline);
    assert (not (String.ends_with ~suffix:"_with_sink" trampoline));
    assert (String.starts_with ~prefix:"t_invoke_" invoke)
  | other -> failwith (String.concat "," other)
;;

let%test_unit "callback with a result" =
  match names (emit (Gad.Build.Scalar I32) []) with
  | [ _; trampoline; receive; _ ] ->
    assert (String.ends_with ~suffix:"_with_sink" trampoline);
    assert (String.starts_with ~prefix:"t_receive_" receive)
  | other -> failwith (String.concat "," other)
;;

let%test_unit "invoker parameters" =
  Qc.run (G.int_inclusive 0 5) ~f:(fun n ->
    let args = List.init n (fun _ -> Gad.Build.Scalar Gad.I32) in
    let invoke =
      List.find_map
        (function
          | C.Func f when String.starts_with ~prefix:"t_invoke_" f.name -> Some f
          | _ -> None)
        (emit Gad.Build.Unit args)
    in
    match invoke with
    | Some f -> if List.length f.params <> n + 1 then failwith "parameters"
    | None -> failwith "no invoker")
;;
