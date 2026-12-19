module Select = Xport_backend_common.Select
module Naming = Xport_backend_common.Naming

let naming : Naming.t =
  { flatten = (fun scope name -> String.concat "_" (scope @ [ name ]))
  ; reserved_members = [ "clone" ]
  ; reserved_by = "Toy"
  }
;;

let select ?classes functions =
  Select.run Test_profile.strict naming (Fixture.graph ?classes functions)
;;

let%expect_test "name collisions" =
  let open Gad.Build in
  let selected =
    select
      [ fn "b_f" ~scope:[ "a" ] []
      ; fn "f" ~scope:[ "a"; "b" ] []
      ; fn "f" ~scope:[ "a"; "b" ] [ param "x" (Scalar I32) ]
      ]
  in
  List.iter print_endline selected.warnings;
  Printf.printf "%d\n" (List.length selected.functions);
  [%expect
    {|
    skipped a::b::f: another declaration is already called a_b_f in Toy
    skipped a::b::f: another declaration is already called a_b_f in Toy
    1
    |}]
;;

let%expect_test "overloads and refused functions" =
  let open Gad.Build in
  let selected =
    select
      [ fn "f" [ param "x" (Scalar I32) ]
      ; fn "f" [ param "x" Str ]
      ; fn "bad" [ param "cb" (Callback (Unit, [])) ~dir:Out ]
      ]
  in
  List.iter print_endline selected.warnings;
  Printf.printf "%d\n" (List.length selected.functions);
  [%expect
    {|
    skipped bad: callback parameters must be inputs
    2
    |}]
;;

let%expect_test "reserved and repeated members" =
  let open Gad.Build in
  let c =
    { (cls "C") with
      ctors = [ fn "new" [] ]
    ; methods =
        [ fn "clone" [], false; fn "ok" [], false; fn "ok" [ param "n" (Scalar I32) ], false ]
    }
  in
  let selected = select ~classes:[ c ] [] in
  List.iter print_endline selected.warnings;
  let k = List.hd selected.classes in
  Printf.printf "%d methods\n" (List.length k.methods);
  [%expect
    {|
    skipped C::clone: clone is a name Toy reserves
    2 methods
    |}]
;;

let%expect_test "setters need a getter" =
  let open Gad.Build in
  let c =
    { (cls "C") with
      ctors = [ fn "new" [] ]
    ; accessors =
        [ fn "n" ~ret:(Scalar I32) [], `Getter
        ; fn "n" [ param "value" (Scalar I32) ], `Setter
        ; fn "m" [ param "value" (Scalar I32) ], `Setter
        ]
    }
  in
  let k = List.hd (select ~classes:[ c ] []).classes in
  List.iter (fun f -> print_endline (Gad.Function.export_symbol f)) k.accessors;
  [%expect
    {|
    xp_toy__C__get_n
    xp_toy__C__set_n
    |}]
;;

let%test_unit "class views" =
  let open Gad.Build in
  let c =
    { (cls "C") with
      ctors = [ fn "new" [] ]
    ; methods = [ fn "m" [], false ]
    ; accessors = [ fn "n" ~ret:(Scalar I32) [], `Getter ]
    }
  in
  let selected = select ~classes:[ c ] [ fn "free" [] ] in
  let v = List.hd selected.views in
  assert (List.length v.view_methods = 1 && List.length v.view_accessors = 1);
  assert (List.length selected.emitted = 4)
;;
