(* gdecl check FILE | dump FILE | gen --lang ocaml|cxx FILE   (generated code goes to stdout: one file per run) *)
let read_file path = In_channel.with_open_bin path In_channel.input_all

let load path =
  try Gdecl.Check.of_string (read_file path) with
  | Gdecl.Loc.Error (l, m) ->
      Printf.eprintf "%s: error: %s\n" (Gdecl.Loc.to_string ~file:path l) m;
      exit 1
  | Sys_error m ->
      prerr_endline m;
      exit 2

let usage () =
  prerr_endline "usage: gdecl check FILE | gdecl dump FILE | gdecl gen --lang ocaml|cxx FILE > out";
  exit 2

let () =
  match Array.to_list Sys.argv |> List.tl with
  | [ "check"; file ] ->
      ignore (load file);
      print_endline "ok"
  | [ "dump"; file ] -> print_endline (Gdecl_rt.Schema.to_sexp (load file))
  | [ "gen"; "--lang"; lang; file ] -> (
      let schema = load file in
      let source = Filename.basename file in
      match lang with
      | "ocaml" -> print_string (Gdecl_backend_ocaml.Gen.generate ~source schema)
      | "cxx" -> print_string (Gdecl_backend_cxx.Gen.generate ~source schema)
      | _ -> usage ())
  | _ -> usage ()
