let trials =
  match Sys.getenv_opt "XPORT_QC" with
  | Some "thorough" -> 500
  | Some n ->
    (match int_of_string_opt n with
     | Some n when n > 0 -> n
     | _ -> failwith (Printf.sprintf "XPORT_QC must be 'thorough' or a positive number, not %S" n))
  | None -> 20
;;

let seed =
  match Sys.getenv_opt "XPORT_QC_SEED" with
  | Some s -> s
  | None ->
    Random.self_init ();
    Printf.sprintf "seed-%d" (Random.bits ())
;;

let replay_hint () = Printf.sprintf "replay with XPORT_QC_SEED=%s" seed

let run
      (type a)
      ?(sexp_of : (a -> Sexplib0.Sexp.t) option)
      (gen : a Base_quickcheck.Generator.t)
      ~(f : a -> unit)
  =
  let config =
    { Base_quickcheck.Test.default_config with
      test_count = trials
    ; seed = Base_quickcheck.Test.Config.Seed.Deterministic seed
    }
  in
  try
    Base_quickcheck.Test.run_exn
      ~config
      (module struct
        type t = a

        let quickcheck_generator = gen
        let quickcheck_shrinker = Base_quickcheck.Shrinker.atomic

        let sexp_of_t =
          match sexp_of with
          | Some f -> f
          | None -> fun _ -> Sexplib0.Sexp.Atom "<value>"
        ;;
      end)
      ~f
  with
  | e ->
    Printf.eprintf "property failed; %s\n" (replay_hint ());
    raise e
;;

let sample ?(salt = 0) ?(size = 30) gen n =
  let random = Splittable_random.of_int (Hashtbl.hash (seed, salt)) in
  List.init n (fun _ -> Base_quickcheck.Generator.generate gen ~size ~random)
;;
