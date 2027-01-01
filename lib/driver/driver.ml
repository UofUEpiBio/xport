let ( let* ) = Result.bind
let sections = [ Xport_frontend.Frontend_settings.section; Xport_bindgen.Bindgen_settings.section ]

let gen o =
  let* config = Xport_frontend.Frontend_settings.to_config o in
  let* frontend =
    Xport_frontend.Frontend.run
      ~allow_partial:(Settings.bool o "output.allow_partial")
      ~exe:(Settings.string o "frontend.exe")
      ~config
      ()
  in
  Xport_bindgen.Gen.run
    o
    ~gad:frontend.gad
    ~gad_cbor:frontend.gad_cbor
    ~export_files:frontend.files
    ~export_runtime:frontend.runtime
;;
