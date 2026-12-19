open Gad.Build

let indirection
      ?(extent = Gad.One)
      ?(nullable = false)
      ?(writable = false)
      ?(lifetime = Gad.Call)
      ?(aliasing = Gad.Unique)
      ()
  : Gad.indirection
  =
  { extent; nullable; writable; lifetime; aliasing; why = { by = Inferred; because = "test" } }
;;

let warnings g = (Fixture.output g).warnings

let show name = function
  | [] -> Printf.printf "%s: ok\n" name
  | ws -> Printf.printf "%s: %s\n" name (String.concat "; " ws)
;;

let pointer ?(dir = Gad.In) i =
  warnings (Fixture.graph [ fn "f" [ param ~dir "p" (Pointer (Scalar F32, i)) ] ])
;;

let%expect_test "pointer warnings" =
  show "one value" (pointer (indirection ~nullable:true ()));
  show "counted buffer" (pointer (indirection ~extent:(Count 3) ()));
  show "retained, read-only" (pointer (indirection ~lifetime:Object ()));
  show "retained, written" (pointer (indirection ~writable:true ~lifetime:Object ()));
  show "aliasing" (pointer ~dir:InOut (indirection ~writable:true ~aliasing:Identity ()));
  show "null buffer" (pointer (indirection ~extent:NulTerminated ~nullable:true ()));
  [%expect
    {|
    one value: ok
    counted buffer: ok
    retained, read-only: ok
    retained, written: skipped f: R cannot observe a provider's later writes to retained storage
    aliasing: skipped f: R cannot preserve pointer aliasing: a write through one pointer would have to be visible through the others
    null buffer: skipped f: a buffer is storage and cannot be null in R
    |}]
;;

let%expect_test "callback thread warnings" =
  let stated context by : Gad.invocation =
    { context; why = { by; because = "the provider's contract" } }
  in
  let callback ?invocation () =
    warnings
      (Fixture.graph [ fn "f" [ param ?invocation "visit" (Callback (Unit, [ Scalar I32 ])) ] ])
  in
  show "unspecified" (callback ());
  show "calling thread" (callback ~invocation:(stated CallingThread Inline) ());
  show "any thread" (callback ~invocation:(stated AnyThread Config) ());
  [%expect
    {|
    unspecified: ok
    calling thread: ok
    any thread: skipped f: parameter 'visit': the provider may call it from another thread (stated by config), but an R function can only run on the thread that created it
    |}]
;;

let%expect_test "variant clashes" =
  let problem alternatives =
    let ts =
      match
        Gad.Type.kind
          (List.hd
             (List.rev
                (Gad.Api.types
                   (Gad.Graph.root (Fixture.graph [ fn "f" [ param "x" (Variant alternatives) ] ])))))
      with
      | Variant ts -> ts
      | _ -> []
    in
    Option.value ~default:"ok" (Xport_backend_r.Profile.variant_problem ts)
  in
  print_endline (problem [ Scalar I32; Str ]);
  print_endline (problem [ Scalar I32; Scalar I16 ]);
  print_endline (problem [ Scalar I32; Optional Str ]);
  [%expect
    {|
    ok
    variant alternatives i32 and i16 are both an integer in R, so a value cannot choose
    a variant alternative of kind optional cannot be told apart in R
    |}]
;;
