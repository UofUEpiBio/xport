module Command = Core.Command

let read_file path = In_channel.with_open_bin path In_channel.input_all

let load path =
  try Gdecl.Check.of_string (read_file path) with
  | Gdecl.Loc.Error (l, m) ->
    Printf.eprintf "%s: error: %s\n" (Gdecl.Loc.to_string ~file:path l) m;
    exit 1
  | Sys_error m ->
    prerr_endline m;
    exit 2
;;

let check =
  Command.basic
    ~summary:"check a schema"
    (let%map_open.Command file = anon ("FILE" %: string) in
     fun () ->
       ignore (load file);
       print_endline "ok")
;;

let languages =
  Command.Arg_type.of_alist_exn
    [ "ocaml", Gdecl_backend_ocaml.Gen.generate; "cxx", Gdecl_backend_cxx.Gen.generate ]
;;

let gen =
  Command.basic
    ~summary:"generate code from a schema and write it to stdout"
    (let%map_open.Command generate =
       flag "--lang" ~full_flag_required:() (required languages) ~doc:"LANG ocaml or cxx"
     and file = anon ("FILE" %: string) in
     fun () ->
       let schema = load file in
       match generate ~source:(Filename.basename file) schema with
       | out -> print_string out
       | exception Gdecl_schema.Gen_error ((line, col), m) ->
         Printf.eprintf "%s:%d:%d: error: %s\n" file line col m;
         exit 1)
;;

let () =
  Command_unix.run
    (Command.group ~summary:"check schemas and generate code" [ "check", check; "gen", gen ])
;;
