let keys =
  let key = Settings.key in
  [ key
      "backend.name"
      (Settings.Enum (List.map (fun (f : Backend.t) -> f.name) Backend.all))
      "the output backend (required)"
  ; key
      "backend.r.value_classes"
      (Settings.Enum [ "list"; "s3" ])
      ~default:(Settings.Str "list")
      "R representation for value records"
  ; key
      "backend.r.custom_print"
      Strings
      "qualified value records whose S3 print method is supplied by the package"
  ; key
      "backend.julia.value_classes"
      (Settings.Enum [ "namedtuple"; "struct" ])
      ~default:(Settings.Str "namedtuple")
      "Julia representation for value records"
  ; key
      "output.export_dir"
      Settings.String
      ~default:(Settings.Str "export")
      "archive directory for the export shim"
  ; key
      "output.runtime_dir"
      Settings.String
      ~default:(Settings.Str "runtime")
      "archive directory for the runtime library; export/ and import/ hold each side's runtime"
  ; key
      "output.import_dir"
      Settings.String
      "archive directory for the import shim and binding (default: the backend's own)"
  ; key
      "output.allow_partial"
      Settings.Bool
      ~default:(Settings.Flag false)
      "warn about unsupported declarations and generate the remaining bindings"
  ; key
      "output.emit_gad"
      Settings.Bool
      ~default:(Settings.Flag false)
      "also put gad.cbor and gad.sexp in the archive"
  ; key
      "output.emit_config"
      Settings.Bool
      ~default:(Settings.Flag false)
      "also put the resolved settings in the archive as xport.toml"
  ]
;;

let check t =
  match Settings.string_opt t "backend.name" with
  | Some _ -> Ok t
  | None -> Error "backend.name is required"
;;

let section = { Settings.keys; check }
