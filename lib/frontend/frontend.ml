let ( let* ) = Result.bind
let write_file path data = Out_channel.with_open_bin path (fun oc -> output_string oc data)
let read_file path = In_channel.with_open_bin path In_channel.input_all

type output =
  { gad : Gad.Graph.t
  ; gad_cbor : string
  ; files : Tar.entry list
  ; runtime : Tar.entry list
  }

let runtime_names =
  [ "xport.h"; "xport_cxx.hpp"; "xport_trace.hpp"; "tracefile.hpp"; "tracefile_tags.hpp" ]
;;

let annotation_header = List.assoc "xport.h" Runtime_files.all

let spawn ~exe ~args ~stdout_to =
  match Unix.openfile stdout_to [ Unix.O_WRONLY; O_CREAT; O_TRUNC ] 0o600 with
  | exception Unix.Unix_error (e, _, _) -> Error (stdout_to ^ ": " ^ Unix.error_message e)
  | out ->
    (match Unix.create_process exe (Array.of_list (exe :: args)) Unix.stdin out Unix.stderr with
     | exception Unix.Unix_error (e, _, _) ->
       Unix.close out;
       Error (Printf.sprintf "cannot run the frontend %s: %s" exe (Unix.error_message e))
     | pid ->
       Unix.close out;
       (match Unix.waitpid [] pid with
        | _, Unix.WEXITED 0 -> Ok ()
        | _, Unix.WEXITED n -> Error (Printf.sprintf "the frontend %s exited with status %d" exe n)
        | _, (Unix.WSIGNALED n | Unix.WSTOPPED n) ->
          Error (Printf.sprintf "the frontend %s was killed by signal %d" exe n)))
;;

let run ?(allow_partial = false) ~exe ~config () =
  let dir = Filename.temp_dir "xport" "" in
  let cleanup () = ignore (Sys.command ("rm -rf " ^ Filename.quote dir)) in
  let result =
    let config_path = Filename.concat dir "config.cbor"
    and gad_path = Filename.concat dir "gad.cbor"
    and tar_path = Filename.concat dir "frontend.tar" in
    write_file config_path (Gad.Config.Graph.to_cbor config);
    let* () =
      let args = [ "--config"; config_path; "--gad-out"; gad_path ] in
      let args = if allow_partial then args @ [ "--allow-partial" ] else args in
      spawn ~exe ~args ~stdout_to:tar_path
    in
    let* gad_cbor =
      match read_file gad_path with
      | exception Sys_error _ -> Error "the frontend did not write the GAD"
      | s -> Ok s
    in
    let* gad =
      Result.map_error
        (fun es -> "the frontend's GAD is invalid:\n  " ^ String.concat "\n  " es)
        (Gad.Graph.of_cbor gad_cbor)
    in
    let* () =
      Result.map_error
        (fun es -> "the frontend's GAD breaks a rule:\n  " ^ String.concat "\n  " es)
        (Gad.Check.validate gad)
    in
    let* files =
      Result.map_error (fun e -> "the frontend's tar: " ^ e) (Tar.read (read_file tar_path))
    in
    let* runtime = Tar.select Runtime_files.all runtime_names in
    Ok { gad; gad_cbor; files; runtime }
  in
  cleanup ();
  result
;;
