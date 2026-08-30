open Gdecl

let show src =
  match Parser.file_of_string src with
  | f -> print_string (Printer.print f)
  | exception Loc.Error (l, m) -> Printf.printf "%d:%d: %s\n" l.line l.col m

let%expect_test "a small schema parses and prints canonically" =
  show
    {|schema Toy -- comment
data Dim a = Fixed Int | Dynamic | Both { lo : Int, hi : Option a }
node Class = { name : String, bases : List (Ref Class) }
  invariant ok : forall b in bases. b != self && length name > 0
  acyclic bases
  unique name within Api.classes
node Api = { classes : List (Ref Class) }
root Api|};
  [%expect
    {|
    schema Toy

    data Dim a = Fixed Int | Dynamic | Both { lo : Int, hi : Option a }

    node Class = { name : String, bases : List (Ref Class) }
      invariant ok : (forall b in bases. ((b != self) && (length name > 0)))
      acyclic bases
      unique name within Api.classes

    node Api = { classes : List (Ref Class) }

    root Api
    |}]

let%expect_test "precedence: * over +, comparison over &&, && over ||, not over comparison" =
  show {|schema T
node N = { a : Int }
  invariant p : 1 + 2 * 3 == 7 && not a < 2 || true
root N|};
  [%expect
    {|
    schema T

    node N = { a : Int }
      invariant p : ((((1 + (2 * 3)) == 7) && (not (a < 2))) || true)

    root N
    |}]

let%expect_test "the binder dot needs a space after it; a glued dot is a field access" =
  show {|schema T
node N = { xs : List (Ref N) }
  invariant p : forall x in xs. x.xs == xs
root N|};
  [%expect
    {|
    schema T

    node N = { xs : List (Ref N) }
      invariant p : (forall x in xs. (x.xs == xs))

    root N
    |}]

let%expect_test "syntax errors are located" =
  show "schema T\nnode N = { a Int }\nroot N";
  [%expect {| 2:14: expected `:` after the field name, found `Int` |}];
  show "node N = {}";
  [%expect {| 1:1: expected `schema` at the start of the file, found `node` |}];
  show "schema T\ndata D = \nroot D";
  [%expect {| 3:1: expected a capitalised name as a constructor name, found `root` |}];
  show "schema T\nnode N = { a : Int }\n  invariant p : 1 < 2 < 3\nroot N";
  [%expect {| 3:23: comparisons do not chain; parenthesise one side |}];
  show "schema T\nnode N = { a : \"x }\nroot N";
  [%expect {| 2:16: unterminated string literal |}];
  show "schema T\nnode N = { a : Int } #\nroot N";
  [%expect {| 2:22: unexpected character '#' |}];
  show "schema T\nnode N = { a : Int }\nroot N extra";
  [%expect {| 3:8: unexpected `extra` after the root declaration |}]
