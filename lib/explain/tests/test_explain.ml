let ok = function
  | Ok v -> v
  | Error e -> failwith e
;;

let toy_gad () =
  ok
    (Result.map_error
       (String.concat "; ")
       (Gad.Build.api
          ~library:"toy"
          [ { (Gad.Build.fn
                 "add"
                 ~scope:[ "m" ]
                 ~ret:(Gad.Build.Scalar F64)
                 [ Gad.Build.param "a" (Gad.Build.Scalar F64) ])
              with
              export_symbol = "xp_toy__m_add__1"
            }
          ]))
;;

let%expect_test "explain prints a function's signature and who decided it" =
  print_string (Option.get (Explain.describe (toy_gad ()) "m::add"));
  print_endline
    (match Explain.describe (toy_gad ()) "nope" with
     | None -> "none"
     | Some _ -> "some");
  [%expect
    {|
    m::add
      kind: free function
      export symbol: xp_toy__m_add__1
      source: m::add
      decided by: inferred (built by Gad.Build)
      throws: no nameable std::exception type found
      a: f64; owned, read-only, non-null
          inferred: built by Gad.Build
      result: f64; owned, read-only, non-null
          inferred: built by Gad.Build
    none
    |}]
;;
