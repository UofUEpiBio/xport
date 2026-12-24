open Xport_driver
module Command = Core.Command

let die fmt =
  Printf.ksprintf
    (fun m ->
       prerr_endline ("xport: " ^ m);
       exit 1)
    fmt
;;

let load_gad path =
  match In_channel.with_open_bin path In_channel.input_all with
  | exception Sys_error e -> die "%s" e
  | s ->
    (match Gad.Graph.of_cbor s with
     | Ok g -> g
     | Error es -> die "%s: invalid GAD:\n  %s" path (String.concat "\n  " es))
;;

let options_param =
  let%map_open.Command config =
    flag
      "--config"
      ~full_flag_required:()
      (optional string)
      ~doc:"FILE.toml read settings from this file"
  and lang =
    flag
      "--lang"
      ~aliases:[ "-l" ]
      ~full_flag_required:()
      (optional string)
      ~doc:"NAME select the output backend (r, julia, dot)"
  and set =
    flag
      "--set"
      ~full_flag_required:()
      (listed string)
      ~doc:"KEY=VALUE set a key, overriding the TOML (KEY+=VALUE appends to a list key)"
  in
  fun () ->
    let set =
      match lang with
      | None -> set
      | Some name -> ("backend.name=" ^ name) :: set
    in
    match Options.resolve_file ~cwd:(Sys.getcwd ()) ?config ~set () with
    | Ok options -> options
    | Error e -> die "%s" e
;;

let settings_readme () =
  "Select a backend with --lang NAME (-l NAME), --set backend.name=NAME, or [backend] name = \
   \"NAME\" in the TOML. Explicit --set options override --lang and the TOML.\n\n\
   Relative paths are relative to the current directory on the command line and to the config\n\
   file in the TOML."
;;

let gen =
  Command.basic
    ~summary:"generate bindings and write them to stdout as a tar archive"
    ~readme:settings_readme
    (let%map_open.Command options = options_param in
     fun () ->
       match Gen.run (options ()) with
       | Ok tar ->
         set_binary_mode_out stdout true;
         print_string tar
       | Error e -> die "%s" e)
;;

let config =
  Command.basic
    ~summary:"print the resolved settings and where each came from"
    ~readme:(fun () ->
      settings_readme ()
      ^ "\n\nKeys (set in the TOML as [section] key = ..., or with --set):\n"
      ^ Options.help ())
    (let%map_open.Command options = options_param in
     fun () -> print_string (Options.describe (options ())))
;;

let explain =
  Command.basic
    ~summary:"explain how a declaration was bound"
    (let%map_open.Command path =
       flag "--gad" ~full_flag_required:() (required string) ~doc:"FILE.cbor the GAD to read"
     and symbol = anon ("SYMBOL" %: string) in
     fun () ->
       match Explain.describe (load_gad path) symbol with
       | Some text -> print_string text
       | None -> die "no declaration named %s in %s" symbol path)
;;

let dump_gad =
  Command.basic
    ~summary:"print a GAD as sexp"
    (let%map_open.Command path = anon ("FILE.cbor" %: string) in
     fun () -> print_endline (Gad.Graph.to_sexp (load_gad path)))
;;

let annotation_header =
  Command.basic
    ~summary:"print the provider's xport.h"
    (Command.Param.return (fun () ->
       match Runtime.files [ "xport.h" ] with
       | Ok [ header ] -> print_string header.contents
       | Error e -> die "%s" e
       | Ok _ -> die "expected one annotation header"))
;;

let () =
  Command_unix.run
    (Command.group
       ~summary:"generate bindings from a provider library to a consumer language"
       [ "gen", gen
       ; "config", config
       ; "explain", explain
       ; "dump-gad", dump_gad
       ; "annotation-header", annotation_header
       ])
;;
