open Gad.Build

let%test_unit "scalar function shim" =
  let g =
    Fixture.graph
      [ { (fn "add" ~ret:(Scalar F64) [ param "a" (Scalar F64); param "b" (Scalar F64) ]) with
          export_symbol = "xp_toy__add__0badcafe"
        }
      ]
  in
  let text = Fixture.shim g in
  List.iter
    (fun needle -> assert (Fixture.contains text needle))
    [ "double v0 = xp_r_arg_f64(arg0, fn, \"a\");"
    ; "xp_status status = xp_toy__add__0badcafe(v0, v1, &out, &err);"
    ; "xp_r_raise_export_error(fn, status, err);"
    ; "return xp_r_ret_f64(out, fn);"
    ; "{\"xp_r_toy__add__0badcafe\", (DL_FUNC)&xp_r_toy__add__0badcafe, 2},"
    ]
;;

let%test_unit "boxed outputs" =
  let g =
    Fixture.graph
      [ fn "bump" ~ret:Str [ param "n" (Scalar I32) ~dir:Gad.InOut ]
      ; fn "fill" [ param "out" Str ~dir:Gad.Out ]
      ]
  in
  let text = Fixture.shim g in
  assert (Fixture.contains text "xp_status status = s_bump(v0, &out, &out0, &release, &err);");
  assert (Fixture.contains text "xp_status status = s_fill(&out0, &release, &err);");
  assert (Fixture.contains text "return xp_r_convert_then_release(xp_r_convert_xp_r_s_bump");
  assert (Fixture.contains text "static const char *const names[] = {\"result\", \"n\"};")
;;

let%test_unit "borrowed results" =
  let g = Fixture.graph ~classes:[ Test_wrappers.counter ] [] in
  let text = Fixture.shim g in
  assert (
    Fixture.contains text "xp_r_prepare_handle(&xp_toy__type_Counter, arg0, xp_r_finalize_Counter)");
  assert (
    Fixture.contains
      text
      "xp_r_prepare_handle(&xp_toy__type_Counter, R_NilValue, xp_r_finalize_Counter)");
  assert (Fixture.contains text "xp_r_release_handle(arg0, &xp_toy__type_Counter")
;;

let%test_unit "routine registration" =
  let g =
    Fixture.graph
      ~classes:[ Test_wrappers.counter ]
      [ fn "a" []; fn "b" [ param "x" (Scalar I32) ] ]
  in
  let text = Fixture.shim g in
  let registered =
    List.length
      (List.filter
         (fun line ->
            let line = String.trim line in
            String.starts_with ~prefix:"{\"xp_r_" line
            && not (String.starts_with ~prefix:"{\"xp_r_score_" line))
         (String.split_on_char '\n' text))
  in
  (* a, b, then the class: ctor, add, peer, getter, setter and release *)
  assert (registered = 8)
;;

let%test_unit "pointers as optionals and vectors" =
  let indirection ?(extent = Gad.One) ?(nullable = false) () : Gad.indirection =
    { extent
    ; nullable
    ; writable = false
    ; lifetime = Call
    ; aliasing = Unique
    ; why = { by = Inferred; because = "test" }
    }
  in
  let helpers i = Fixture.shim (Fixture.graph [ fn "f" [ param "p" (Pointer (Scalar F32, i)) ] ]) in
  let one = helpers (indirection ~nullable:true ())
  and buffer = helpers (indirection ~extent:(Count 3) ()) in
  assert (Fixture.contains one "has_value");
  assert (Fixture.contains buffer "xp_array" && not (Fixture.contains buffer "has_value"))
;;

let routines_named text prefix =
  let rec go from acc =
    match String.index_from_opt text from '"' with
    | None -> acc
    | Some i ->
      (match String.index_from_opt text (i + 1) '"' with
       | None -> acc
       | Some j ->
         let word = String.sub text (i + 1) (j - i - 1) in
         go (j + 1) (if String.starts_with ~prefix word then word :: acc else acc))
  in
  List.sort_uniq compare (go 0 [])
;;

let%test_unit "overload scorers are the converters" =
  let g = Fixture.graph [ fn "f" [ param "x" (Scalar I32) ]; fn "f" [ param "x" Str ] ] in
  let binding = Fixture.file g "R/toy.R" in
  assert (Fixture.contains binding ".Call(\"xp_r_score_i32\", x, PACKAGE = \"toy\")");
  assert (Fixture.contains binding ".Call(\"xp_r_score_str\", x, PACKAGE = \"toy\")");
  let shim = Fixture.shim g in
  assert (Fixture.contains shim "xp_r_try_arg_i32(x, &v, &verdict, \"argument\") ? verdict.cost");
  assert (not (Fixture.contains shim "R_tryCatchError"))
;;

let%test_unit "every scorer the binding calls is registered" =
  Qc.run
    (Base_quickcheck.Generator.both (Test_helpers.value_type 2) (Test_helpers.value_type 2))
    ~f:(fun (a, b) ->
      let g = Fixture.graph [ fn "f" [ param "x" a ]; fn "f" [ param "x" b ] ] in
      let called = routines_named (Fixture.file g "R/toy.R") "xp_r_score_" in
      let registered = routines_named (Fixture.shim g) "xp_r_score_" in
      List.iter (fun routine -> if not (List.mem routine registered) then failwith routine) called)
;;
