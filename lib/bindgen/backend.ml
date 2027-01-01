let ( let* ) = Result.bind

type t =
  { name : string
  ; dir : string
  ; runtime : string list
  ; generate : Gad.Graph.t -> (Tar.entry list * string list, string) result
  }

let r options =
  { name = "r"
  ; dir = "r"
  ; runtime =
      [ "xport_r.h"
      ; "xport_r_arrays.h"
      ; "xport_r_base.h"
      ; "xport_r_callbacks.h"
      ; "xport_r_errors.h"
      ; "xport_r_handles.h"
      ; "xport_r_snapshots.h"
      ; "xport_r_values.h"
      ]
  ; generate =
      (fun g ->
        let* generated = Xport_backend_r.generate ~options g in
        let* runtime = Tar.select Runtime_files.all [ "xport_r.R" ] in
        let runtime =
          List.map (fun file -> { file with Tar.path = "R/00-xport-runtime.R" }) runtime
        in
        let files = List.map (fun (path, contents) -> { Tar.path; contents }) generated.files in
        Ok (runtime @ files, generated.warnings))
  }
;;

let julia ?(runtime_dir = "runtime") ?(import_dir = "julia") options =
  let depth = if import_dir = "" then 0 else List.length (String.split_on_char '/' import_dir) in
  let runtime_path =
    String.concat
      "/"
      (List.init (depth + 1) (fun _ -> "..") @ [ runtime_dir; "import"; "xport_julia.jl" ])
  in
  { name = "julia"
  ; dir = "julia"
  ; runtime = [ "xport_julia.h"; "xport_julia.jl" ]
  ; generate =
      (fun g ->
        let* generated = Xport_backend_julia.generate ~options ~runtime_path g in
        let files = List.map (fun (path, contents) -> { Tar.path; contents }) generated.files in
        Ok (files, generated.warnings))
  }
;;

let dot =
  { name = "dot"
  ; dir = "dot"
  ; runtime = []
  ; generate =
      (fun graph ->
        Ok ([ { Tar.path = "api.dot"; contents = Xport_backend_dot.generate graph } ], []))
  }
;;

let all = [ r Xport_backend_r.defaults; julia Xport_backend_julia.defaults; dot ]

let find
      ?(r_options = Xport_backend_r.defaults)
      ?(julia_options = Xport_backend_julia.defaults)
      ?runtime_dir
      ?import_dir
      name
  =
  List.find_opt
    (fun f -> f.name = name)
    [ r r_options; julia ?runtime_dir ?import_dir julia_options; dot ]
;;
