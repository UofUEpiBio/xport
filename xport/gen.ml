let ( let* ) = Result.bind
let cxx_frontend_runtime = [ "xport.h"; "xport_abi.h"; "xport_cxx.hpp" ]

let run o =
  let* config = Options.to_config o in
  let r_options : Xport_backend_r.options =
    { s3_structs = Options.string o "backend.r.value_classes" = "s3"
    ; custom_print = Options.strings o "backend.r.custom_print"
    }
  in
  let* backend =
    Option.to_result
      ~none:(Printf.sprintf "no backend %S" (Options.string o "backend.name"))
      (Backend.find ~r_options (Options.string o "backend.name"))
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
  let* runtime = Runtime.files (cxx_frontend_runtime @ backend.runtime) in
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
      [ Options.string o "output.shim_dir", frontend.files
      ; Option.value ~default:backend.dir (Options.string_opt o "output.backend_dir"), backend_files
      ; Options.string o "output.runtime_dir", runtime
      ; "", extra
      ]
  in
  Tar.write entries
;;
