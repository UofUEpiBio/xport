let ( let* ) = Result.bind

let export_runtime =
  [ "xport.h"; "xport_cxx.hpp"; "xport_trace.hpp"; "tracefile.hpp"; "tracefile_tags.hpp" ]
;;

let run o =
  let* config = Options.to_config o in
  let r_options : Xport_backend_r.options =
    { s3_structs = Options.string o "backend.r.value_classes" = "s3"
    ; custom_print = Options.strings o "backend.r.custom_print"
    }
  in
  let julia_options : Xport_backend_julia.options =
    { struct_values = Options.string o "backend.julia.value_classes" = "struct" }
  in
  let runtime_dir = Options.string o "output.runtime_dir" in
  let import_dir = Options.string_opt o "output.import_dir" in
  let* backend =
    Option.to_result
      ~none:(Printf.sprintf "no backend %S" (Options.string o "backend.name"))
      (Backend.find
         ~r_options
         ~julia_options
         ~runtime_dir
         ?import_dir
         (Options.string o "backend.name"))
  in
  let allow_partial = Options.bool o "output.allow_partial" in
  let* frontend = Frontend.run ~allow_partial ~exe:(Options.string o "frontend.exe") ~config () in
  let* backend_files, warnings =
    Result.map_error (fun e -> backend.name ^ " backend: " ^ e) (backend.generate frontend.gad)
  in
  let* () =
    match warnings with
    | [] -> Ok ()
    | warnings when allow_partial ->
      List.iter
        (fun w -> prerr_endline ("xport: warning: " ^ backend.name ^ " backend: " ^ w))
        warnings;
      Ok ()
    | warnings ->
      Error
        (backend.name
         ^ " backend cannot generate complete bindings:\n  "
         ^ String.concat "\n  " warnings
         ^ "\nUse --set output.allow_partial=true to generate partial bindings.")
  in
  let* abi = Runtime.files [ "xport_abi.h"; "xport_checks.h"; "xport_utf8.h" ] in
  let* export_runtime = Runtime.files export_runtime in
  let* import_runtime = Runtime.files backend.runtime in
  let extra =
    (if Options.bool o "output.emit_gad"
     then
       [ { Tar.path = "gad.cbor"; contents = frontend.gad_cbor }
       ; { Tar.path = "gad.sexp"; contents = Gad.Graph.to_sexp frontend.gad ^ "\n" }
       ]
     else [])
    @
    if Options.bool o "output.emit_config"
    then [ { Tar.path = "xport.toml"; contents = Options.to_toml o } ]
    else []
  in
  let* entries =
    Tar.mux
      [ Options.string o "output.export_dir", frontend.files
      ; Option.value ~default:backend.dir import_dir, backend_files
      ; runtime_dir, abi
      ; runtime_dir ^ "/export", export_runtime
      ; runtime_dir ^ "/import", import_runtime
      ; "", extra
      ]
  in
  Tar.write entries
;;
