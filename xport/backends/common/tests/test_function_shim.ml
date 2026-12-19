module C = Xport_lang.C
module Function_shim = Xport_backend_common.Function_shim

let shim f = C.print (Function_shim.emit (module Test_derive.Toy) ~has_callbacks:false f)

let index text needle =
  let n = String.length needle in
  let rec go i =
    if i + n > String.length text
    then failwith ("missing " ^ needle)
    else if String.sub text i n = needle
    then i
    else go (i + 1)
  in
  go 0
;;

let%test_unit "call order" =
  let open Gad.Build in
  let f =
    Fixture.function_of
      "f"
      [ fn "f" ~ret:(Scalar F64) [ param "a" (Scalar F64); param "b" (Scalar F64) ] ]
  in
  let text = shim f in
  assert (index text "double v0 = t_arg_double(arg0" < index text "double v1 = t_arg_double(arg1");
  assert (index text "double v1" < index text "memset(&out");
  assert (index text "memset(&out" < index text "xp_status status = s_f(v0, v1, &out, &err)");
  assert (index text "xp_error * err = NULL" < index text "xp_status status")
;;

let%test_unit "release slot" =
  let open Gad.Build in
  let text f = shim (Fixture.function_of "f" [ f ]) in
  assert (not (Test_derive.count (text (fn "f" ~ret:(Scalar F64) [])) "xp_release" > 0));
  assert (Test_derive.count (text (fn "f" ~ret:Str [])) "xp_release release" = 1)
;;
