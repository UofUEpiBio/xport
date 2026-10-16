open Base_quickcheck
module G = Generator
module M = Gad.Marshal
open G.Let_syntax

let tuple2 a b = G.both a b
let tuple3 a b c = G.both a (G.both b c) |> G.map ~f:(fun (x, (y, z)) -> x, y, z)
let natives = [ M.Int32; M.Float64; M.Logical ]

let edges =
  List.concat_map
    (fun d ->
       match M.integer_range d with
       | Some { lo; hi } -> [ lo - 1; lo; hi; hi + 1 ]
       | None -> [])
    M.all_dtypes
  @ [ 0; 1; -1; (1 lsl 24) + 1; 1 lsl 31 ]
;;

let int_value = G.union [ G.of_list edges; G.int_inclusive (-(1 lsl 33)) (1 lsl 33) ]

let float_value =
  G.union
    [ (let%map i = int_value in
       float_of_int i)
    ; G.of_list [ 0.5; -2.5; Float.nan; Float.infinity; Float.neg_infinity; 3.5e38; 3.4e38; 1e300 ]
    ; G.float_uniform_exclusive (-1e10) 1e10
    ]
;;

let int32_values = -(1 lsl 31) + 1, (1 lsl 31) - 1

let reference native dtype v =
  let whole_in lo hi = Float.is_integer v && v >= float_of_int lo && v <= float_of_int hi in
  match native, dtype with
  | M.Logical, Gad.Bool -> true
  | M.Logical, _ | _, Gad.Bool -> false
  | M.Float64, Gad.F64 -> true
  | M.Float64, Gad.F32 -> (not (Float.is_finite v)) || Float.abs v <= 3.4028234663852886e38
  | M.Int32, Gad.F64 -> true
  | M.Int32, Gad.F32 -> whole_in (-(1 lsl 24)) (1 lsl 24)
  | _, d ->
    (match M.integer_range d with
     | Some { lo; hi } -> whole_in lo hi
     | None -> false)
;;

let%test_unit "an argument plan accepts what the reference accepts (double source)" =
  Qc.run
    (tuple2 (G.of_list M.all_dtypes) float_value)
    ~f:(fun (dtype, v) ->
      let plan = M.accepts (M.argument M.Float64 dtype) v in
      if plan <> reference M.Float64 dtype v
      then failwith (Printf.sprintf "%s %h: plan %b" (M.dtype_name dtype) v plan))
;;

let%test_unit "an argument plan accepts what the reference accepts (integer source)" =
  Qc.run
    (tuple2 (G.of_list M.all_dtypes) (G.int_inclusive (fst int32_values) (snd int32_values)))
    ~f:(fun (dtype, i) ->
      let v = float_of_int i in
      let plan = M.accepts (M.argument M.Int32 dtype) v in
      if plan <> reference M.Int32 dtype v
      then failwith (Printf.sprintf "%s %d: plan %b" (M.dtype_name dtype) i plan))
;;

let%test_unit "integer edge values are decided exactly at both ends of each range" =
  List.iter
    (fun dtype ->
       match M.integer_range dtype with
       | None -> ()
       | Some { lo; hi } ->
         let check v expected =
           let got = M.accepts (M.argument M.Float64 dtype) (float_of_int v) in
           if got <> expected then failwith (Printf.sprintf "%s %d: %b" (M.dtype_name dtype) v got)
         in
         check lo true;
         check hi true;
         check (lo - 2) false;
         check (hi + 2) false)
    M.all_dtypes
;;

let%test_unit "the one-compare range test matches two compares" =
  Qc.run
    (tuple3 (G.int_inclusive (-1000) 1000) (G.int_inclusive 0 2000) (G.int_inclusive (-4000) 4000))
    ~f:(fun (lo, width, v) ->
      let r = { M.lo; hi = lo + width } in
      if M.in_range r v <> (v >= r.lo && v <= r.hi) then failwith "in_range")
;;

let%test_unit "a result plan keeps exactly what the consumer can represent" =
  Qc.run
    (tuple2 (G.of_list M.all_dtypes) int_value)
    ~f:(fun (dtype, v) ->
      let { M.check; _ } = M.result dtype in
      let plan =
        match check with
        | None -> true
        | Some r -> M.in_range r v
      in
      let in_dtype =
        match M.integer_range dtype with
        | Some r -> M.in_range r v
        | None -> true
      in
      (* a value outside the dtype cannot occur, so compare only inside it *)
      if in_dtype && M.integer_range dtype <> None
      then (
        let representable =
          match (M.result dtype).native with
          | M.Int32 -> v <> -(1 lsl 31)
          | M.Float64 -> abs v <= 1 lsl 53
          | M.Logical -> true
        in
        if plan <> representable
        then failwith (Printf.sprintf "%s %d: plan %b" (M.dtype_name dtype) v plan)))
;;

let%expect_test "the coercion matrix for R's three scalar kinds" =
  List.iter
    (fun native ->
       List.iter
         (fun d ->
            let cell =
              match M.argument native d with
              | M.Identity -> "identity"
              | Widen -> "widen"
              | Check_int { lo; hi } -> Printf.sprintf "int[%d,%d]" lo hi
              | Float_to_int { lo; hi } -> Printf.sprintf "whole[%d,%d]" lo hi
              | Check_float32 -> "f32"
              | Reject -> "reject"
            in
            Printf.printf "%s " cell)
         M.all_dtypes;
       print_newline ())
    natives;
  [%expect
    {|
    reject int[-128,127] int[-32768,32767] identity widen int[0,255] int[0,65535] int[0,4294967295] int[0,9007199254740992] int[-16777216,16777216] widen
    reject whole[-128,127] whole[-32768,32767] whole[-2147483648,2147483647] whole[-9007199254740992,9007199254740992] whole[0,255] whole[0,65535] whole[0,4294967295] whole[0,9007199254740992] f32 identity
    identity reject reject reject reject reject reject reject reject reject reject
    |}]
;;
