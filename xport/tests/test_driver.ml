open Xport_driver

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

let sh_quote = Filename.quote

module Str_split = struct
  let on sep s =
    let n = String.length sep in
    let rec go i start acc =
      if i + n > String.length s
      then List.rev (String.sub s start (String.length s - start) :: acc)
      else if String.sub s i n = sep
      then go (i + n) (i + n) (String.sub s start (i - start) :: acc)
      else go (i + 1) start acc
    in
    go 0 0 []
  ;;
end

let fake_frontend ~dir ~gad_cbor ~tar ~exit_code =
  let write name data =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc data)
  in
  write "gad.cbor" gad_cbor;
  write "out.tar" tar;
  let script = Filename.concat dir "frontend.sh" in
  write
    "frontend.sh"
    (Printf.sprintf
       "#!/bin/sh\n\
        [ \"$1\" = --config ] && [ -f \"$2\" ] || exit 9\n\
        cp %s \"$4\"\n\
        cat %s\n\
        exit %d\n"
       (sh_quote (Filename.concat dir "gad.cbor"))
       (sh_quote (Filename.concat dir "out.tar"))
       exit_code);
  Unix.chmod script 0o755;
  script
;;

let settings ?(set = []) () =
  ok
    (Options.resolve
       ~cwd:"/proj"
       ~config:
         { file = "/proj/c.toml"
         ; text = "[backend]\nname = \"r\"\n[library]\nname = \"toy\"\n[input]\nheader = \"a.h\"\n"
         }
       ~set
       ())
;;

let config () = ok (Options.to_config (settings ()))

let%expect_test "the frontend protocol: a config file in, a GAD file and a tar out" =
  let dir = Filename.temp_dir "xport_test" "" in
  let tar = ok (Tar.write [ { Tar.path = "xp_toy.h"; contents = "/* h */" } ]) in
  let exe = fake_frontend ~dir ~gad_cbor:(Gad.Graph.to_cbor (toy_gad ())) ~tar ~exit_code:0 in
  (match Frontend.run ~exe ~config:(config ()) () with
   | Ok o ->
     Printf.printf
       "files: %s; functions: %d\n"
       (String.concat "," (List.map (fun (e : Tar.entry) -> e.path) o.files))
       (List.length (Gad.Api.functions (Gad.Graph.root o.gad)))
   | Error e -> print_endline e);
  let bad = fake_frontend ~dir ~gad_cbor:"not cbor" ~tar ~exit_code:0 in
  (match Frontend.run ~exe:bad ~config:(config ()) () with
   | Ok _ -> ()
   | Error e -> print_endline e);
  let failing = fake_frontend ~dir ~gad_cbor:"" ~tar:"" ~exit_code:3 in
  (match Frontend.run ~exe:failing ~config:(config ()) () with
   | Ok _ -> ()
   | Error e -> print_endline (String.concat "<dir>" (Str_split.on dir e)));
  (match Frontend.run ~exe:"/nonexistent/xport-frontend-cxx" ~config:(config ()) () with
   | Ok _ -> ()
   | Error e -> print_endline e);
  ignore (Sys.command ("rm -rf " ^ sh_quote dir));
  [%expect
    {|
    files: xp_toy.h; functions: 1
    the frontend's GAD is invalid:
      cbor: CBOR.Error("truncated: len 8 pos 1 need 14")
    the frontend <dir>/frontend.sh exited with status 3
    cannot run the frontend /nonexistent/xport-frontend-cxx: No such file or directory
    |}]
;;

let%expect_test "the whole driver: config, fake frontend, R backend, one deterministic tar" =
  let dir = Filename.temp_dir "xport_test" "" in
  let cfg = Filename.concat dir "c.toml" in
  Out_channel.with_open_bin cfg (fun oc ->
    output_string
      oc
      "[backend]\nname = \"r\"\n[library]\nname = \"toy\"\n[input]\nheader = \"a.h\"\n");
  let tar = ok (Tar.write [ { Tar.path = "xp_toy.h"; contents = "/* h */" } ]) in
  let gad = toy_gad () in
  let gad_cbor = Gad.Graph.to_cbor gad in
  let exe = fake_frontend ~dir ~gad_cbor ~tar ~exit_code:0 in
  let options ?(set = []) exe =
    ok (Options.resolve_file ~cwd:dir ~config:cfg ~set:(("frontend.exe=" ^ exe) :: set) ())
  in
  let default_entries = ok (Tar.read (ok (Gen.run (options exe)))) in
  assert (
    not
      (List.exists
         (fun (e : Tar.entry) -> e.path = "gad.cbor" || e.path = "gad.sexp")
         default_entries));
  let enabled = options ~set:[ "output.emit_gad=true"; "output.emit_config=true" ] exe in
  let out = ok (Gen.run enabled) in
  let entries = ok (Tar.read out) in
  let contents path = (List.find (fun (e : Tar.entry) -> e.path = path) entries).contents in
  assert (contents "gad.cbor" = gad_cbor);
  assert (contents "gad.sexp" = Gad.Graph.to_sexp gad ^ "\n");
  List.iter (fun (e : Tar.entry) -> print_endline e.path) entries;
  Printf.printf "deterministic: %b\n" (out = ok (Gen.run enabled));
  let clash = ok (Tar.write [ { Tar.path = "NAMESPACE"; contents = "" } ]) in
  let exe = fake_frontend ~dir ~gad_cbor:(Gad.Graph.to_cbor (toy_gad ())) ~tar:clash ~exit_code:0 in
  (match Gen.run (options ~set:[ "output.export_dir=r" ] exe) with
   | Ok _ -> ()
   | Error e -> print_endline e);
  ignore (Sys.command ("rm -rf " ^ sh_quote dir));
  [%expect
    {|
    export/xp_toy.h
    gad.cbor
    gad.sexp
    r/NAMESPACE
    r/R/00-xport-runtime.R
    r/R/toy.R
    r/src/toy_shim.c
    runtime/export/tracefile.hpp
    runtime/export/tracefile_tags.hpp
    runtime/export/xport.h
    runtime/export/xport_cxx.hpp
    runtime/export/xport_trace.hpp
    runtime/import/xport_r.h
    runtime/import/xport_r_arrays.h
    runtime/import/xport_r_base.h
    runtime/import/xport_r_callbacks.h
    runtime/import/xport_r_errors.h
    runtime/import/xport_r_handles.h
    runtime/import/xport_r_snapshots.h
    runtime/import/xport_r_values.h
    runtime/xport_abi.h
    runtime/xport_checks.h
    runtime/xport_utf8.h
    xport.toml
    deterministic: true
    path collision: r/NAMESPACE is produced twice
    |}]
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
