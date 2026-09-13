open Base_quickcheck
open Gdecl_rt
module G = Generator
open G.Let_syntax

let finite_float =
  G.union
    [ G.of_list [ 0.0; -0.0; 1.5; Float.infinity; Float.neg_infinity; 1e300; 5e-324 ]
    ; G.float_uniform_exclusive (-1e6) 1e6
    ]
;;

let rec value d : Value.t G.t =
  let leaf =
    G.union
      [ (let%map i = G.int in
         Value.Int (Int64.of_int i))
      ; (let%map f = finite_float in
         Value.Float f)
      ; (let%map b = G.bool in
         Value.Bool b)
      ; (let%map s = G.string in
         Value.Str s)
      ; (let%map s = G.string in
         Value.Bytes s)
      ; G.return Value.Null
      ]
  in
  if d = 0
  then leaf
  else
    G.union
      [ leaf
      ; (let%map l = G.list (value (d - 1)) in
         Value.Arr l)
      ]
;;

let value = value 3

let ok = function
  | Ok v -> v
  | Error e -> failwith e
;;

let%expect_test "cbor round trip" =
  Qc.run value ~f:(fun v ->
    if not (Value.equal v (ok (Value_cbor.of_string (Value_cbor.to_string v)))) then failwith "cbor");
  [%expect {| |}]
;;

let%expect_test "sexp round trip (flat and pretty)" =
  Qc.run value ~f:(fun v ->
    if not (Value.equal v (ok (Value_sexp.of_string (Value_sexp.to_string v)))) then failwith "sexp";
    if not (Value.equal v (ok (Value_sexp.of_string (Value_sexp.to_string_pretty ~width:20 v))))
    then failwith "pretty");
  [%expect {| |}]
;;

let%expect_test "sexp and cbor agree" =
  Qc.run value ~f:(fun v ->
    let a = ok (Value_cbor.of_string (Value_cbor.to_string v))
    and b = ok (Value_sexp.of_string (Value_sexp.to_string v)) in
    if not (Value.equal a b) then failwith "codecs disagree");
  [%expect {| |}]
;;

let%expect_test "cbor decoding never crashes on garbage" =
  Qc.run G.string ~f:(fun s ->
    match Value_cbor.of_string s with
    | Ok _ | Error _ -> ());
  [%expect {| |}]
;;

let%expect_test "known encodings" =
  let hex s =
    String.concat
      ""
      (List.init (String.length s) (fun i -> Printf.sprintf "%02x" (Char.code s.[i])))
  in
  List.iter
    (fun v -> print_endline (hex (Value_cbor.to_string v)))
    Value.
      [ Int 0L
      ; Int 23L
      ; Int 24L
      ; Int 500L
      ; Int (-1L)
      ; Int (-25L)
      ; Int (Int64.of_int max_int)
      ; Int (Int64.of_int min_int)
      ; Bool true
      ; Null
      ; Str "a"
      ; Arr [ Int 1L; Arr [] ]
      ; Float 1.5
      ];
  [%expect
    {|
    00
    17
    1818
    1901f4
    20
    3818
    1b3fffffffffffffff
    3b3fffffffffffffff
    f5
    f6
    6161
    820180
    fb3ff8000000000000
    |}]
;;

let%expect_test "an int beyond 63 bits is an encode error in cbor" =
  (try ignore (Value_cbor.to_string (Value.Int Int64.max_int)) with
   | Failure m -> print_endline m);
  [%expect {| integer 9223372036854775807 does not fit in an OCaml int (cbor) |}]
;;

let%expect_test "nan and sexp text" =
  print_endline (Value_sexp.to_string (Float Float.nan));
  print_endline (Value_sexp.to_string (Float 1.0));
  print_endline (Value_sexp.to_string (Float 0.1));
  print_endline (Value_sexp.to_string (Str "a\"b\n\x01"));
  print_endline (Value_sexp.to_string (Bytes "AB"));
  print_endline
    (Value_sexp.to_string_pretty
       ~width:10
       (Arr [ Arr [ Int 1L; Int 2L; Int 3L ]; Arr [ Int 4L; Int 5L; Int 6L ] ]));
  [%expect
    {|
    nan
    1.0
    0.1
    (s"a\"b\n\001")
    (b 4142)
    ((1 2 3) (4 5 6))
    |}];
  (match Value_sexp.of_string "(1 2" with
   | Error e -> print_endline e
   | Ok _ -> ());
  (match Value_sexp.of_string "foo" with
   | Error e -> print_endline e
   | Ok _ -> ());
  (match Value_cbor.of_string "\x1b\xff\xff\xff\xff\xff\xff\xff\xff" with
   | Error e -> print_endline e
   | Ok _ -> ());
  (match Value_cbor.of_string "\x82\x01" with
   | Error e -> print_endline e
   | Ok _ -> ());
  [%expect
    {|
    sexp: Failure("Sexplib.Sexp.of_string: incomplete S-expression while in state Parsing_list: (1 2")
    sexp: unknown atom foo
    cbor: CBOR.Error("extract_number: 18446744073709551615")
    cbor: CBOR.Error("truncated: len 2 pos 2 need 1")
    |}]
;;
