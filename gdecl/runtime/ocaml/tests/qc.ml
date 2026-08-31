(* Property-test driver: 20 trials by default, XPORT_QC=thorough for 500. The seed is random per run
   (override with XPORT_QC_SEED) and is printed on failure, so a failure replays and shrinks. *)
let trials = match Sys.getenv_opt "XPORT_QC" with Some "thorough" -> 500 | _ -> 20

let seed =
  match Sys.getenv_opt "XPORT_QC_SEED" with
  | Some s -> s
  | None ->
      Random.self_init ();
      Printf.sprintf "seed-%d" (Random.bits ())

let run (type a) ?(sexp_of : (a -> Sexplib0.Sexp.t) option) (gen : a Base_quickcheck.Generator.t)
    ~(f : a -> unit) =
  let config =
    {
      Base_quickcheck.Test.default_config with
      test_count = trials;
      seed = Base_quickcheck.Test.Config.Seed.Deterministic seed;
    }
  in
  try
    Base_quickcheck.Test.run_exn ~config
      (module struct
        type t = a

        let quickcheck_generator = gen
        let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic

        let sexp_of_t =
          match sexp_of with Some f -> f | None -> fun _ -> Sexplib0.Sexp.Atom "<value>"
      end)
      ~f
  with e ->
    Printf.eprintf "property failed; replay with XPORT_QC_SEED=%s\n" seed;
    raise e
