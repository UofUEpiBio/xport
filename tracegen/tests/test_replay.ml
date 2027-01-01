let gad =
  let open Gad.Build in
  let run =
    fn
      "run"
      [ param "f" (Callback (Scalar F64, [ Scalar F64 ])); param "x" (Scalar F64) ]
      ~ret:(Scalar F64)
  in
  let counter =
    { (cls "Counter") with
      ctors = [ fn "new" [] ~ret:(Handle "Counter") ]
    ; methods = [ fn "add" [ param "k" (Scalar I32) ], false ]
    }
  in
  let bumper = fn "bumper" [] ~ret:(Callback (Unit, [ Inout (Scalar I32) ])) in
  let fill = fn "fill" [ param "f" (Callback (Unit, [ Inout (Scalar I32) ])) ] ~ret:Unit in
  match api ~library:"toy" ~classes:[ counter ] [ run; bumper; fill ] with
  | Ok g -> g
  | Error e -> failwith (String.concat "; " e)
;;

let symbol name =
  let api = Gad.Graph.root gad in
  let members =
    List.concat_map (fun c -> Gad.Class.ctors c @ Gad.Class.methods c) (Gad.Api.classes api)
  in
  List.find (fun f -> Gad.Function.name f = name) (Gad.Api.functions api @ members)
  |> Gad.Function.export_symbol
;;

let script records =
  let header = Tracefile.Header { gad_hash = "hash"; library = "toy" } in
  let trace = Tracegen.Trace_tree.read gad ~gad_hash:"hash" (header :: records) in
  let text = Tracegen.R_replay.generate gad trace in
  (* The runtime comes first and is the same every time. *)
  let rec from i =
    if
      String.sub text i 9 = "\ncb1 <- x"
      || List.mem (String.sub text i 7) [ "\nh1 <- "; "\nf1 <- " ]
    then String.sub text (i + 1) (String.length text - i - 1)
    else from (i + 1)
  in
  print_string (from 0)
;;

let call seq name = Tracefile.Call { seq; thread = 0; symbol = symbol name }
let handle object_id = Tracefile.Handle { object_id; class_id = 1 }

let%expect_test "methods, callbacks and failures" =
  script
    [ call 1 "new"
    ; Done { seq = 1 }
    ; handle 1
    ; call 2 "add"
    ; handle 1
    ; Int 3L
    ; Failure { seq = 2; kind = 1; type_name = "std::runtime_error"; message = "no"; subject = "" }
    ; call 3 "run"
    ; Function { callee = 1 }
    ; Float 2.
    ; Callback { seq = 4; thread = 0; callee = 1 }
    ; Float 2.
    ; call 5 "add"
    ; handle 1
    ; Int 1L
    ; Done { seq = 5 }
    ; Done { seq = 4 }
    ; Float 0.5
    ; Done { seq = 3 }
    ; Float 0.5
    ; Release { object_id = 1 }
    ];
  [%expect
    {|
    cb1 <- xp_stub(
      "cb1",
      function(a1) {
        xp_same(a1, 2, "cb1, call 1, argument a1")
        h1$add(1L)
        0.5
      }
    )
    h1 <- Counter$new()
    xp_fails(h1$add(3L), "exception", "std::runtime_error", "no", "call 2, xp_toy__Counter__add")
    xp_same(run(cb1, 2), 0.5, "call 3, s_run")
    xp_release("h1")
    xp_finish()
    |}]
;;

let%expect_test "a returned function that writes to its argument" =
  script
    [ call 1 "bumper"
    ; Done { seq = 1 }
    ; Function { callee = 1 }
    ; Callback { seq = 2; thread = 0; callee = 1 }
    ; View { source = 2 }
    ; Int 1L
    ; Accessor { seq = 3; thread = 0; source = 2; operation = Set }
    ; Int 6L
    ; Done { seq = 3 }
    ; Done { seq = 2 }
    ];
  [%expect
    {|
    f1 <- bumper()
    res2 <- f1(1L)
    xp_same(res2$arg1, 6L, "call 2 of function 1")
    xp_finish()
    |}]
;;

let%expect_test "calls from two threads overlap" =
  let on thread seq = Tracefile.Call { seq; thread; symbol = symbol "add" } in
  script
    [ call 1 "new"
    ; Done { seq = 1 }
    ; handle 1
    ; on 0 2
    ; handle 1
    ; Int 2L
    ; on 1 3
    ; handle 1
    ; Int 3L
    ; Done { seq = 2 }
    ; Done { seq = 3 }
    ];
  [%expect
    {|
    h1 <- Counter$new()
    h1$add(2L)
    h1$add(3L)
    xp_finish()
    |}]
;;

(* The second thread's call ends first, so it is replayed first, and so is its callback. *)
let%expect_test "one callback shared by overlapping threads" =
  let run thread seq = Tracefile.Call { seq; thread; symbol = symbol "run" } in
  let callback thread seq x =
    [ Tracefile.Callback { seq; thread; callee = 1 }; Float x; Done { seq }; Float x ]
  in
  script
    ([ run 0 1; Function { callee = 1 }; Float 1.; run 1 2; Function { callee = 1 }; Float 2. ]
     @ callback 0 3 1.
     @ callback 1 4 2.
     @ [ Done { seq = 2 }; Float 2.; Done { seq = 1 }; Float 1. ]);
  [%expect
    {|
    cb1 <- xp_stub(
      "cb1",
      function(a1) {
        xp_same(a1, 2, "cb1, call 1, argument a1")
        2
      },
      function(a1) {
        xp_same(a1, 1, "cb1, call 2, argument a1")
        1
      }
    )
    xp_same(run(cb1, 2), 2, "call 2, s_run")
    xp_same(run(cb1, 1), 1, "call 1, s_run")
    xp_finish()
    |}]
;;

let%test "a trace of another GAD is refused" =
  match
    Tracegen.Trace_tree.read gad ~gad_hash:"other" [ Header { gad_hash = "hash"; library = "toy" } ]
  with
  | _ -> false
  | exception Tracegen.Trace_tree.Invalid _ -> true
;;

let%expect_test "a refused write is replayed as a write" =
  script
    [ call 1 "fill"
    ; Function { callee = 1 }
    ; Callback { seq = 2; thread = 0; callee = 1 }
    ; View { source = 2 }
    ; Int 1L
    ; Accessor { seq = 3; thread = 0; source = 2; operation = Set }
    ; Int 6L
    ; Failure { seq = 3; kind = 1; type_name = ""; message = "refused"; subject = "" }
    ; Failure { seq = 2; kind = 1; type_name = ""; message = "refused"; subject = "" }
    ; Failure { seq = 1; kind = 1; type_name = ""; message = "refused"; subject = "" }
    ];
  [%expect
    {|
    cb1 <- xp_stub(
      "cb1",
      function(a1) {
        xp_same(a1, 1L, "cb1, call 1, argument a1")
        list(arg1 = 6L)
      }
    )
    xp_fails(fill(cb1), "exception", "", "refused", "call 1, s_fill")
    xp_finish()
    |}]
;;

let%expect_test "numbers R would misread in decimal are written in hex" =
  List.iter
    (fun f ->
       let trace = [ call 1 "run"; Function { callee = 1 }; Float f; Done { seq = 1 }; Float f ] in
       script trace)
    [ 0.1; 1. /. 3.; 1e-20 ];
  [%expect
    {|
    cb1 <- xp_stub("cb1")
    xp_same(run(cb1, 0.1), 0.1, "call 1, s_run")
    xp_finish()
    cb1 <- xp_stub("cb1")
    xp_same(run(cb1, 0x1.5555555555555p-2), 0x1.5555555555555p-2, "call 1, s_run")
    xp_finish()
    cb1 <- xp_stub("cb1")
    xp_same(run(cb1, 0x1.79ca10c924223p-67), 0x1.79ca10c924223p-67, "call 1, s_run")
    xp_finish()
    |}]
;;
