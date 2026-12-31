let read_file path = In_channel.with_open_bin path In_channel.input_all

let generate ~language ~gad_path ~trace_path =
  let ( let* ) = Result.bind in
  let gad_cbor = read_file gad_path in
  let in_gad errors = gad_path ^ ": " ^ String.concat "; " errors in
  let* g = Result.map_error in_gad (Gad.Graph.of_cbor gad_cbor) in
  let* records =
    Result.map_error (fun e -> trace_path ^ ": " ^ e) (Tracefile.read (read_file trace_path))
  in
  match language with
  | "r" ->
    (try
       let trace = Tracegen.Trace_tree.read g ~gad_hash:(Digest.string gad_cbor) records in
       Ok (Tracegen.R_replay.generate g trace)
     with
     | Tracegen.Trace_tree.Invalid message -> Error message)
  | "julia" -> Error "Julia replay scripts are not written yet"
  | other -> Error ("unknown language " ^ other)
;;

let () =
  let language = ref "r" in
  let gad_path = ref "" in
  let trace_path = ref "" in
  let usage = "tracegen --gad gad.cbor [-l r] trace.cbor" in
  Arg.parse
    [ "--gad", Arg.Set_string gad_path, "FILE the GAD the trace was recorded from"
    ; "-l", Arg.Set_string language, "LANG the language to replay in (r)"
    ]
    (fun path -> trace_path := path)
    usage;
  if !gad_path = "" || !trace_path = ""
  then (
    prerr_endline usage;
    exit 2);
  match generate ~language:!language ~gad_path:!gad_path ~trace_path:!trace_path with
  | Ok script -> print_string script
  | Error message ->
    prerr_endline ("tracegen: " ^ message);
    exit 1
;;
