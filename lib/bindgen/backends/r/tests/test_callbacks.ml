open Gad.Build

let header =
  "#include \"xport_abi.h\"\n\
   xp_status s_apply(xp_callback f, double x, double *out, xp_error **err);\n\
   xp_status s_apply_then(xp_callback f, xp_callback then, double x, double *out, xp_error **err);\n\
   xp_status s_recover(xp_callback f, double x, double *out, xp_error **err);\n\
   xp_status s_echo(xp_callback f, xp_callback *out, xp_error **err);\n\
   xp_status s_returned(int32_t *out, xp_error **err);\n"
;;

let%test_unit "callback jumps" =
  let callback = Callback (Scalar F64, [ Scalar F64 ]) in
  let takes name callbacks =
    fn
      name
      ~ret:(Scalar F64)
      (List.map (fun f -> param f callback) callbacks @ [ param "x" (Scalar F64) ])
  in
  let g =
    Fixture.graph
      [ takes "apply" [ "f" ]
      ; takes "apply_then" [ "f"; "cleanup" ]
      ; takes "recover" [ "f" ]
      ; fn "echo" ~ret:callback [ param "f" callback ]
      ; fn "returned" ~ret:(Scalar I32) []
      ]
  in
  let dir = Filename.temp_dir "xport_callbacks" "" in
  let write name text =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text)
  in
  List.iter (fun (path, text) -> write (Filename.basename path) text) (Fixture.output g).files;
  write "xp_toy.h" header;
  let here name = Filename.quote (Filename.concat (Sys.getcwd ()) name) in
  ignore
    (Test_compile.run_capture
       (Printf.sprintf
          "cp callbacks.c callbacks.R %s && export XPORT_RUNTIME=%s ABI=%s && cd %s && \
           PKG_CPPFLAGS=\"-I. -I$ABI -I$XPORT_RUNTIME\" R CMD SHLIB -o toy.so toy_shim.c \
           callbacks.c 2>&1 && Rscript callbacks.R 2>&1"
          (Filename.quote dir)
          (here "../../../../../support/import/r")
          (here "../../../../../support/abi")
          (Filename.quote dir)));
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))
;;
