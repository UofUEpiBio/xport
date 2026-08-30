open Gdecl

(* One test per type-error message. [body] is wrapped into a schema with a root node [R]. *)
let err ?(root = "root R") src =
  match Check.of_string (Printf.sprintf "schema T\n%s\n%s" src root) with
  | _ -> print_endline "accepted"
  | exception Loc.Error (l, m) -> Printf.printf "%d:%d: %s\n" (l.line - 1) l.col m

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

let%expect_test "invariant errors" =
  let n body =
    Printf.sprintf
      "node R = { a : Int, s : String, o : Option Int, xs : List (Ref R), r : Ref R }\n  %s" body
  in
  err (n "invariant p : q");
  [%expect {| 2:17: unbound name `q` |}];
  err (n "invariant p : a");
  [%expect {| 2:3: invariant `p` must be Bool, found Int |}];
  err (n "invariant p : a.b == 1");
  [%expect {| 2:18: cannot access field `b` of a value of type Int |}];
  err (n "invariant p : r.zz == 1");
  [%expect {| 2:18: node `R` has no field `zz` |}];
  err (n "invariant p : length a > 0");
  [%expect {| 2:17: `length` needs a List, String or Bytes, found Int |}];
  err (n "invariant p : is_some a");
  [%expect {| 2:17: `is_some` needs an Option, found Int |}];
  err (n "invariant p : not a");
  [%expect {| 2:17: the operand of `not` must be Bool, found Int |}];
  err (n "invariant p : a && true");
  [%expect {| 2:19: the left side of a boolean operator must be Bool, found Int |}];
  err (n "invariant p : s + 1 == 2");
  [%expect {| 2:19: the left side of arithmetic must be Int, found String |}];
  err (n "invariant p : a == s");
  [%expect {| 2:19: cannot compare Int with String |}];
  err (n "invariant p : r < r");
  [%expect {| 2:19: values of type Ref R cannot be ordered |}];
  err (n "invariant p : forall x in a. true");
  [%expect {| 2:17: a quantifier ranges over a List, found Int |}];
  err (n "invariant p : forall x in xs. x");
  [%expect {| 2:17: the body of a quantifier must be Bool, found Ref R |}];
  err (n "invariant p : true\n  invariant p : true");
  [%expect {| 3:3: duplicate invariant `p` |}];
  err (n "acyclic a");
  [%expect
    {| 2:3: `acyclic a` needs a field of type Ref R, Option (Ref R) or List (Ref R), found Int |}];
  err (n "acyclic nope");
  [%expect {| 2:3: node `R` has no field `nope` |}];
  err (n "unique a within R.xs");
  [%expect {| accepted |}];
  err (n "unique a within Q.xs");
  [%expect {| 2:3: `unique ... within` needs a path Root.field, where Root is the root node `R` |}];
  err (n "unique a within R.a");
  [%expect {| 2:3: `R.a` must be a List (Ref R) for `unique ... within` |}];
  err (n "unique nope within R.xs");
  [%expect {| 2:3: node `R` has no field `nope` |}]
