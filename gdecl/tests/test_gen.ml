let try_gen gen src =
  match gen ~source:"t.gdecl" (Gdecl.Check.of_string src) with
  | _ -> print_endline "ok"
  | exception Gdecl_schema.Gen_error ((line, col), m) -> Printf.printf "%d:%d: %s\n" line col m
;;

let%expect_test "OCaml name clashes" =
  let ocaml = Gdecl_backend_ocaml.Gen.generate in
  let node n = Printf.sprintf "schema T\nnode %s = { a : Int }\nroot %s" n n in
  List.iter (fun n -> try_gen ocaml (node n)) [ "R"; "Graph"; "Builder"; "Gdecl_rt"; "T"; "Stdlib" ];
  try_gen ocaml "schema T\ndata Foo_bar = A\ndata FooBar = B\nnode N = { a : Int }\nroot N";
  try_gen ocaml "schema T\ndata FooBody = A\nnode Foo = { a : Int }\nroot Foo";
  try_gen ocaml "schema T\ndata Graph = A\ndata Result = B\nnode N = { a : Int }\nroot N";
  [%expect
    {|
    ok
    2:1: node Graph becomes a module that clashes with the generated module Graph
    2:1: node Builder becomes a module that clashes with the generated module Builder
    ok
    2:1: node T becomes the OCaml type `t`, which clashes with Graph.t and Builder.t
    ok
    3:1: `FooBar` clashes with `Foo_bar` in the generated OCaml (both become the OCaml type `foo_bar`)
    3:1: `Foo` clashes with `FooBody` in the generated OCaml (both become the OCaml type `foo_body`)
    ok
    |}]
;;

let%expect_test "C++ name clashes" =
  let cxx = Gdecl_backend_cxx.Gen.generate in
  try_gen cxx "schema T\nnode Builder = { a : Int }\nroot Builder";
  try_gen cxx "schema T\nnode R = { a : Int }\nroot R";
  [%expect
    {|
    2:1: the name Builder is reserved by the C++ generator
    ok
    |}]
;;
