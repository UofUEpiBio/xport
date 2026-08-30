(* The invariant evaluator on tiny hand-written documents: one schema, one clause per operator. *)
open Gdecl
open Gdecl_rt

let schema =
  Check.of_string
    {|schema E
data P = { lo : Int, hi : Int }
node N = { a : Int, f : Float, s : String, o : Option Int, xs : List Int, p : P, r : Ref N }
  invariant arith : a * 2 + 1 == 7
  invariant order : f < 2.5 && s >= "a"
  invariant opt : is_some o
  invariant any : exists x in xs. x == 9
  invariant all : forall x in xs. x > 0
  invariant rec_ : p.lo <= p.hi
  invariant via_ref : r.a == a
  invariant not_ : not (length s == 0)
root N|}

let doc ?(a = 3) ?(f = 1.5) ?(s = "b") ?(o = Value.Arr [ Value.Int 1L ]) ?(xs = [ 9; 2 ]) ?(lo = 1)
    ?(hi = 2) () =
  let i n = Value.Int (Int64.of_int n) in
  Value.Arr
    [
      Value.Str "E";
      i 0;
      Value.Arr
        [
          Value.Arr
            [
              i 0;
              i a;
              Value.Float f;
              Value.Str s;
              o;
              Value.Arr (List.map i xs);
              Value.Arr [ i lo; i hi ];
              i 0;
            ];
        ];
    ]

let show d =
  match Validate.check schema d with [] -> print_endline "ok" | l -> List.iter print_endline l

let%expect_test "each operator, satisfied and violated" =
  show (doc ());
  [%expect {| ok |}];
  show (doc ~a:4 ());
  [%expect {| N#0: invariant arith violated |}];
  show (doc ~f:3.0 ());
  [%expect {| N#0: invariant order violated |}];
  show (doc ~s:"" ());
  [%expect {|
    N#0: invariant order violated
    N#0: invariant not_ violated
    |}];
  show (doc ~o:Value.Null ());
  [%expect {| N#0: invariant opt violated |}];
  show (doc ~xs:[ 1; 2 ] ());
  [%expect {| N#0: invariant any violated |}];
  show (doc ~xs:[ 9; 0 ] ());
  [%expect {| N#0: invariant all violated |}];
  show (doc ~lo:5 ~hi:2 ());
  [%expect {| N#0: invariant rec_ violated |}]

let%expect_test "nan makes every ordered comparison false" =
  show (doc ~f:Float.nan ());
  [%expect {| N#0: invariant order violated |}]

let%expect_test "the embedded schema survives its own text form" =
  let again = Result.get_ok (Schema.of_sexp (Schema.to_sexp schema)) in
  print_endline (string_of_bool (again = schema));
  [%expect {| true |}]

let%expect_test "structural errors name the path" =
  let i n = Value.Int (Int64.of_int n) in
  let bad_node =
    Value.Arr
      [
        i 0;
        i 1;
        Value.Str "x";
        Value.Str "b";
        Value.Null;
        Value.Arr [ Value.Null ];
        Value.Arr [ i 1 ];
        i 7;
      ]
  in
  print_endline
    (String.concat "\n"
       (Validate.check schema (Value.Arr [ Value.Str "E"; i 0; Value.Arr [ bad_node ] ])));
  [%expect
    {|
    N#0.f: expected Float, found string
    N#0.xs[0]: expected Int, found null
    N#0.p: expected record of 2 fields, found list of 1
    N#0.r: ref 7 out of range (1 nodes)
    |}]
