open Gad.Build

let%test_unit "function wrappers" =
  let g =
    Fixture.graph
      [ { (fn "add" ~ret:(Scalar F64) [ param "a" (Scalar F64); param "b" (Scalar F64) ]) with
          export_symbol = "xp_toy__add__0badcafe"
        }
      ]
  in
  let text = Fixture.file g "R/toy.R" in
  assert (Fixture.contains text "add <- function(a, b) {");
  assert (Fixture.contains text ".Call(\"xp_r_toy__add__0badcafe\", a, b, PACKAGE = \"toy\")");
  let lines = String.split_on_char '\n' (Fixture.file g "NAMESPACE") in
  assert (List.mem "export(add)" lines);
  assert (List.mem "useDynLib(toy, .registration = TRUE)" lines)
;;

let%test_unit "invalid and duplicate names" =
  let g =
    Fixture.graph
      ~library:"l"
      [ fn "if" ~scope:[ "a" ] [ param "next" (Scalar Bool) ]
      ; fn "b_f" ~scope:[ "a" ] []
      ; fn "f" ~scope:[ "a"; "b" ] []
      ]
  in
  let o = Fixture.output g in
  let text = List.assoc "R/l.R" o.files in
  assert (Fixture.contains text "a_if <- function(`next`)");
  assert (Test_helpers.count text "a_b_f <- function" = 1);
  assert (o.warnings = [ "skipped a::b::f: another declaration is already called a_b_f in R" ])
;;

let%test_unit "overloads dispatch" =
  let g = Fixture.graph [ fn "f" [ param "x" (Scalar I32) ]; fn "f" [ param "x" Str ] ] in
  let text = Fixture.file g "R/toy.R" in
  assert (Fixture.contains text ".xp_overload(");
  assert (Fixture.contains text "f <- function(...)")
;;

let counter =
  let c = cls "Counter" in
  { c with
    ctors = [ fn "new" [ param "start" (Scalar I32) ] ]
  ; methods =
      [ fn "add" ~ret:(Scalar I32) [ param "n" (Scalar I32) ], false
      ; ( { (fn "peer" ~ret:(Handle "Counter") []) with
            ret_access = { own = Gad.Borrowed Gad.Self; writable = true; nullable = true }
          }
        , false )
      ]
  ; accessors =
      [ fn "count" ~ret:(Scalar I32) [], `Getter
      ; fn "count" [ param "value" (Scalar I32) ], `Setter
      ]
  }
;;

let%test_unit "class wrappers" =
  let g = Fixture.graph ~classes:[ counter ] [] in
  let text = Fixture.file g "R/toy.R" in
  assert (Fixture.contains text "Counter <- R6::R6Class(");
  assert (Fixture.contains text "active = list(");
  assert (Fixture.contains text "invisible(self)");
  assert (Fixture.contains text ".xp_wrap(Counter,");
  assert (Fixture.contains (Fixture.file g "NAMESPACE") "export(Counter)")
;;

let%expect_test "reserved member names" =
  let c = { (cls "C") with methods = [ fn "clone" [], false; fn "ok" [], false ] } in
  List.iter print_endline (Fixture.output (Fixture.graph ~classes:[ c ] [])).warnings;
  [%expect {| skipped C::clone: clone is a name R6 reserves |}]
;;

let%test_unit "custom print methods" =
  let g = Fixture.graph [ fn "reading" ~ret:(Struct ("Reading", [ "value", Scalar I32 ])) [] ] in
  let namespace custom_print =
    String.split_on_char
      '\n'
      (Fixture.file ~options:{ s3_structs = true; custom_print } g "NAMESPACE")
  in
  assert (List.mem "S3method(print, toy.Reading)" (namespace []));
  let custom = namespace [ "Reading" ] in
  assert (List.mem "export(Reading)" custom);
  assert (not (List.mem "S3method(print, toy.Reading)" custom))
;;
