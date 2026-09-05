open Gdecl

let err ?(root = "root R") src =
  match Check.of_string (Printf.sprintf "schema T\n%s\n%s" src root) with
  | _ -> print_endline "accepted"
  | exception Loc.Error (l, m) -> Printf.printf "%d:%d: %s\n" (l.line - 1) l.col m
;;

let%expect_test "type errors" =
  let r = "node R = { a : Int }" in
  (match Check.of_string "schema T\nimport X\nnode R = { a : Int }\nroot R" with
   | _ -> ()
   | exception Loc.Error (l, m) -> Printf.printf "%d:%d: %s\n" l.line l.col m);
  [%expect {| 2:8: import X: imports are not supported yet (a library is a single schema) |}];
  err (r ^ "\ndata Int = A");
  [%expect {| 2:1: `Int` is a builtin type name and cannot be redefined |}];
  err (r ^ "\ndata D = A\ndata D = B");
  [%expect {| 3:1: duplicate definition of type `D` |}];
  err "node R = { a : Foo }";
  [%expect {| 1:16: unknown type `Foo` |}];
  err "node R = { a : Int Int }";
  [%expect {| 1:16: `Int` takes no type arguments |}];
  err "node R = { a : List }";
  [%expect {| 1:16: `List` takes exactly one type argument |}];
  err "node R = { a : Ref Foo }";
  [%expect {| 1:20: unknown type `Foo` |}];
  err "data D = A\nnode R = { a : Ref D }";
  [%expect {| 2:20: Ref needs a node type, but `D` is data |}];
  err "node R = { a : R }";
  [%expect {| 1:16: `R` is a node; refer to it with `Ref R` |}];
  err "data P a b = P a b\nnode R = { x : P Int }";
  [%expect {| 2:16: `P` expects 2 type arguments, found 1 |}];
  err "data D a = A b\nnode R = { x : Int }";
  [%expect {| 1:14: unknown type variable `b` |}];
  err "data D a a = A\nnode R = { x : Int }";
  [%expect {| 1:1: duplicate type parameter `a` |}];
  err "node R = { x : Int, x : Int }";
  [%expect {| 1:21: duplicate field `x` |}];
  err "data D = A | A\nnode R = { x : Int }";
  [%expect {| 1:14: duplicate constructor `A` |}];
  err "data T = T T\nnode R = { x : Int }";
  [%expect
    {| 1:1: data type `T` has no finite values: every constructor needs a `T` inside itself |}];
  err "data T = Leaf | Node T T\nnode R = { x : T }";
  [%expect {| accepted |}];
  err (r ^ "") ~root:"root Q";
  [%expect {| 2:1: unknown root node `Q` |}];
  err "data D = A\nnode R = { x : Int }" ~root:"root D";
  [%expect {| 3:1: root must be a node, but `D` is data |}]
;;

let%expect_test "acyclic errors" =
  let n body =
    Printf.sprintf
      "node R = { a : Int, xs : List (Ref R), o : Option (Ref R), r : Ref R }\n  %s"
      body
  in
  err (n "acyclic xs");
  [%expect {| accepted |}];
  err (n "acyclic o");
  [%expect {| accepted |}];
  err (n "acyclic r");
  [%expect {| accepted |}];
  err (n "acyclic a");
  [%expect
    {| 2:11: `acyclic a` needs a field of type Ref R, Option (Ref R) or List (Ref R), found Int |}];
  err (n "acyclic nope");
  [%expect {| 2:11: node `R` has no field `nope` |}]
;;
