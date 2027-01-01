open Base_quickcheck
module G = Generator
module Overload = Xport_backend_common.Overload
module Operators = Xport_backend_common.Operators
module Marshal = Gad.Marshal

let%test_unit "groups keep first-use order" =
  Qc.run
    (G.list (G.map (G.both (G.int_inclusive 0 4) G.int) ~f:(fun (k, v) -> k, v)))
    ~f:(fun members ->
      let groups = Overload.groups (fun (k, _) -> string_of_int k) members in
      if List.length (List.concat groups) <> List.length members then failwith "lost a member";
      List.iter
        (fun group ->
           let key = fst (List.hd group) in
           if not (List.for_all (fun (k, _) -> k = key) group) then failwith "mixed keys";
           let original = List.filter (fun (k, _) -> k = key) members in
           if original <> group then failwith "order within a group")
        groups;
      let firsts = List.map (fun g -> fst (List.hd g)) groups in
      let expected =
        List.fold_left
          (fun seen (k, _) -> if List.mem k seen then seen else seen @ [ k ])
          []
          members
      in
      if firsts <> expected then failwith "order of groups")
;;

let%test_unit "only a rejected cell is impossible" =
  List.iter
    (fun native ->
       List.iter
         (fun dtype ->
            let cell = Marshal.argument native dtype in
            let rank = Overload.rank cell in
            if cell = Marshal.Reject <> (rank = Overload.Impossible)
            then failwith (Marshal.dtype_name dtype))
         Marshal.all_dtypes)
    [ Marshal.Logical; Int32; Float64 ]
;;

let%expect_test "a const method stands behind the writable one, whatever it promises not to write" =
  let open Gad.Build in
  let model writable = param ~access:{ by_value with writable } "m" (Handle "M") in
  let call writable = fn "call" [ model writable ] in
  let a = { (cls "A") with methods = [ call true, false; call false, true ] } in
  let graph = Fixture.graph ~classes:[ cls "M"; a ] [] in
  let candidates = List.concat_map Gad.Class.methods (Gad.Api.classes (Gad.Graph.root graph)) in
  List.iter (fun f -> Printf.printf "%d\n" (Overload.receiver_rank ~candidates f)) candidates;
  [%expect
    {|
    1
    -1
    |}]
;;

let%expect_test "operator detection" =
  let open Gad.Build in
  let other = param "other" (Scalar I32) in
  let g =
    Fixture.graph
      [ fn "operator+" []
      ; fn "operator+" [ other ]
      ; fn "operator%" [ other ]
      ; fn "operator-" [ other; other ]
      ; fn "operator=" [ other ]
      ; fn "plain" []
      ]
  in
  List.iter
    (fun (o : Operators.t) -> Printf.printf "%s %b %s\n" o.op o.unary o.member)
    (Operators.of_methods (Gad.Api.functions (Gad.Graph.root g)));
  [%expect
    {|
    % false operator%
    + false operator+
    + true operator+
    |}]
;;
