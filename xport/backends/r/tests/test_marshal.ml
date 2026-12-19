open Base_quickcheck
module G = Generator
module M = Gad.Marshal
module R_marshal = Xport_backend_r.Marshal

let tuple2 a b = G.both a b

let int_value =
  G.union
    [ G.of_list
        (List.concat_map
           (fun d ->
              match M.integer_range d with
              | Some { lo; hi } -> [ lo - 1; lo; hi; hi + 1 ]
              | None -> [])
           M.all_dtypes)
    ; G.int_inclusive (-(1 lsl 33)) (1 lsl 33)
    ]
;;

let%test_unit "result plans" =
  Qc.run
    (tuple2 (G.of_list M.all_dtypes) int_value)
    ~f:(fun (dtype, v) ->
      let { R_marshal.check; _ } = R_marshal.result dtype in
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
          match (R_marshal.result dtype).R_marshal.native with
          | M.Int32 -> v <> -(1 lsl 31)
          | M.Float64 -> abs v <= 1 lsl 53
          | M.Logical -> true
        in
        if plan <> representable
        then failwith (Printf.sprintf "%s %d: plan %b" (M.dtype_name dtype) v plan)))
;;
