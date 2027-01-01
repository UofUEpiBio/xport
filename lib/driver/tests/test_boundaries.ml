open Sexplib

let internal =
  [ "gdecl"
  ; "gdecl_rt"
  ; "gdecl_backend_ocaml"
  ; "gdecl_backend_cxx"
  ; "gad"
  ; "tar"
  ; "abi"
  ; "settings"
  ; "explain"
  ; "xport_frontend"
  ; "xport_bindgen"
  ; "xport_driver"
  ; "xport"
  ; "lang"
  ; "tracefile"
  ; "tracegen"
  ; "xport_backend_common"
  ; "xport_backend_r"
  ; "xport_backend_julia"
  ; "xport_backend_dot"
  ]
;;

let allowed =
  [ "gdecl_schema", []
  ; "gdecl", [ "gdecl_schema" ]
  ; "gdecl_rt", []
  ; "gdecl_backend_ocaml", [ "gdecl_schema" ]
  ; "gdecl_backend_cxx", [ "gdecl_schema" ]
  ; "gad", [ "gdecl_rt" ]
  ; "tar", []
  ; "abi", [ "tar" ]
  ; "settings", []
  ; "explain", [ "gad" ]
  ; "xport_frontend", [ "gad"; "gdecl_rt"; "settings"; "tar" ]
  ; ( "xport_bindgen"
    , [ "abi"
      ; "gad"
      ; "settings"
      ; "tar"
      ; "xport_backend_r"
      ; "xport_backend_julia"
      ; "xport_backend_dot"
      ] )
  ; "xport_driver", [ "settings"; "xport_frontend"; "xport_bindgen" ]
  ; "xport", [ "xport_driver"; "settings"; "xport_frontend"; "explain"; "gad" ]
  ; "lang", []
  ; "tracefile", [] (* The binary shares its library's name. *)
  ; ( "tracegen"
    , [ "tracegen"
      ; "gad"
      ; "gdecl_rt"
      ; "tracefile"
      ; "lang"
      ; "xport_backend_common"
      ; "xport_backend_r"
      ] )
  ; "xport_backend_common", [ "gad"; "lang" ]
  ; "xport_backend_r", [ "gad"; "gdecl_rt"; "xport_backend_common"; "lang" ]
  ; "xport_backend_julia", [ "gad"; "gdecl_rt"; "xport_backend_common"; "lang" ]
  ; "xport_backend_dot", [ "gad" ]
  ; "testkit_qc", []
  ]
;;

let testkit_libraries = [ "testkit_qc" ]

let rec dune_files dir =
  Sys.readdir dir
  |> Array.to_list
  |> List.concat_map (fun name ->
    let path = Filename.concat dir name in
    if name = "dune"
    then [ path ]
    else if name <> "tests" && Sys.is_directory path && name.[0] <> '_' && name.[0] <> '.'
    then dune_files path
    else [])
;;

let field name = function
  | Sexp.List (_ :: rest) ->
    List.find_map
      (function
        | Sexp.List (Sexp.Atom n :: v) when n = name -> Some v
        | _ -> None)
      rest
  | _ -> None
;;

let atoms l =
  List.filter_map
    (function
      | Sexp.Atom a -> Some a
      | _ -> None)
    l
;;

let () =
  let root = "../../.." in
  let failures = ref [] in
  List.iter
    (fun file ->
       let stanzas = Sexp.load_sexps file in
       List.iter
         (fun stanza ->
            match stanza with
            | Sexp.List (Sexp.Atom ("library" | "executable" | "test") :: _) ->
              let name =
                Option.bind (field "name" stanza) (function
                  | [ Sexp.Atom n ] -> Some n
                  | _ -> None)
              in
              let libs = Option.value ~default:[] (Option.map atoms (field "libraries" stanza)) in
              let used = List.filter (fun l -> List.mem l internal) libs in
              let in_testkit = String.starts_with ~prefix:"../../../lib/testkit/" file in
              if (not in_testkit) && List.exists (fun l -> List.mem l testkit_libraries) libs
              then failures := Printf.sprintf "%s: only tests may use testkit" file :: !failures;
              (match name with
               | Some n when List.mem_assoc n allowed ->
                 let ok = List.assoc n allowed in
                 List.iter
                   (fun u ->
                      if not (List.mem u ok)
                      then
                        failures
                        := Printf.sprintf "%s: %s may not depend on %s" file n u :: !failures)
                   used
               | _ -> ())
            | _ -> ())
         stanzas)
    (dune_files root);
  match !failures with
  | [] -> ()
  | l ->
    List.iter prerr_endline (List.rev l);
    exit 1
;;
