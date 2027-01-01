open Gad.Build

(* The stub hands the input array straight back, so one call reads a table and writes one. *)
let stub =
  "#include \"xp_toy.h\"\n\
   xp_status s_echo(xp_array rows, xp_array *out, xp_release *release, xp_error **err) {\n\
  \  *out = rows;\n\
  \  *release = (xp_release){ 0 };\n\
  \  return XP_OK;\n\
   }\n"
;;

let header =
  "#include \"xport_abi.h\"\n\
   typedef struct xp_toy__Row { int32_t id; double score; xp_str label; int64_t hue; uint8_t ok; } \
   xp_toy__Row;\n\
   xp_status s_echo(xp_array rows, xp_array *out, xp_release *release, xp_error **err);\n"
;;

let%test_unit "records cross as data frames" =
  let row =
    Struct
      ( "Row"
      , [ "id", Scalar I32
        ; "score", Scalar F64
        ; "label", Str
        ; "hue", Enum ("Hue", [ "Red", 0; "Blue", 5 ])
        ; "ok", Scalar Bool
        ] )
  in
  let rows =
    Pointer
      ( row
      , { extent = NulTerminated
        ; nullable = false
        ; writable = false
        ; lifetime = Call
        ; aliasing = Unique
        ; why = { by = Inferred; because = "test" }
        } )
  in
  let g = Fixture.graph [ fn "echo" ~ret:rows [ param "rows" rows ] ] in
  let dir = Filename.temp_dir "xport_tables" "" in
  let write name text =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text)
  in
  List.iter (fun (path, text) -> write (Filename.basename path) text) (Fixture.output g).files;
  write "xp_toy.h" header;
  write "stub.c" stub;
  let here name = Filename.quote (Filename.concat (Sys.getcwd ()) name) in
  ignore
    (Test_compile.run_capture
       (Printf.sprintf
          "cp tables.R %s && export ABI=%s RUNTIME=%s && cd %s && PKG_CPPFLAGS=\"-I. -I$ABI \
           -I$RUNTIME\" R CMD SHLIB -o toy.so toy_shim.c stub.c 2>&1 && Rscript tables.R 2>&1"
          (Filename.quote dir)
          (here "../../../../../support/abi")
          (here "../../../../../support/import/r")
          (Filename.quote dir)));
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))
;;
