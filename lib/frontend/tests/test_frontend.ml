open Xport_frontend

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
    (Settings.resolve
       ~sections:[ Frontend_settings.section ]
       ~cwd:"/proj"
       ~config:
         { file = "/proj/c.toml"; text = "[library]\nname = \"toy\"\n[input]\nheader = \"a.h\"\n" }
       ~set
       ())
;;

let config () = ok (Frontend_settings.to_config (settings ()))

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
