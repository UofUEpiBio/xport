open Gad.Build

let run_capture cmd =
  let ic = Unix.open_process_in cmd in
  let out = In_channel.input_all ic in
  match Unix.close_process_in ic with
  | Unix.WEXITED 0 -> out
  | _ -> failwith ("failed: " ^ cmd ^ "\n" ^ out)
;;

let%test_unit "the shim compiles as C99 against R's headers" =
  let scalars =
    List.map
      (fun d -> fn ("id_" ^ Gad.Marshal.dtype_name d) ~ret:(Scalar d) [ param "x" (Scalar d) ])
      Gad.Marshal.all_dtypes
  in
  let color = Enum ("Color", [ "Red", 0; "Blue", 5 ]) in
  let point = Struct ("Point", [ "x", Scalar F64; "label", Str ]) in
  let values =
    [ fn "nothing" []
    ; fn "text" ~ret:Str [ param "s" Str ]
    ; fn "color" ~ret:color [ param "c" color ]
    ; fn "point" ~ret:point [ param "p" point ]
    ; fn "maybe" ~ret:(Optional (Scalar F64)) [ param "v" (Optional (Scalar F64)) ]
    ; fn "pick" ~ret:(Variant [ Scalar I32; Str ]) [ param "v" (Variant [ Scalar I32; Str ]) ]
    ; fn "pair" ~ret:(Tuple [ Scalar I32; Str ]) [ param "t" (Tuple [ Scalar I32; Str ]) ]
    ; fn "bump" [ param "n" (Scalar I32) ~dir:Gad.InOut ]
    ]
  in
  let cls =
    { (cls "K") with ctors = [ fn "new" [] ]; methods = [ fn "get" ~ret:(Scalar I32) [], true ] }
  in
  let g = Fixture.graph ~library:"all" ~classes:[ cls ] (scalars @ values) in
  let dir = Filename.temp_dir "xport_shim" "" in
  let write name text =
    Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc text)
  in
  List.iter
    (fun (path, text) -> if Filename.check_suffix path ".c" then write "shim.c" text)
    (Fixture.output g).files;
  let prototypes =
    "#include \"xport_abi.h\"\n\
     typedef struct xp_all__Point { double x; xp_str label; } xp_all__Point;\n\
     typedef struct xp_all__opt0 { uint8_t has_value; double value; } xp_all__opt0;\n\
     typedef struct xp_all__var0 { uint32_t index; union { int32_t v0; xp_str v1; } value; } \
     xp_all__var0;\n\
     typedef struct xp_all__tup0 { int32_t e0; xp_str e1; } xp_all__tup0;\n\
     xp_status s_nothing(xp_error **err);\n\
     xp_status s_text(xp_str a0, xp_str *out, xp_release *release, xp_error **err);\n\
     xp_status s_color(int64_t a0, int64_t *out, xp_error **err);\n\
     xp_status s_point(xp_all__Point a0, xp_all__Point *out, xp_release *release, xp_error **err);\n\
     xp_status s_maybe(xp_all__opt0 a0, xp_all__opt0 *out, xp_release *release, xp_error **err);\n\
     xp_status s_pick(xp_all__var0 a0, xp_all__var0 *out, xp_release *release, xp_error **err);\n\
     xp_status s_pair(xp_all__tup0 a0, xp_all__tup0 *out, xp_release *release, xp_error **err);\n\
     xp_status s_bump(int32_t a0, int32_t *out0, xp_error **err);\n\
     extern const xp_type_info xp_all__type_K;\n\
     xp_status xp_all__K__release(xp_handle self, xp_error **err);\n\
     xp_status xp_all__K__new(xp_handle *out, xp_error **err);\n\
     xp_status xp_all__K__get(xp_handle self, int32_t *out, xp_error **err);\n"
    ^ String.concat
        ""
        (List.map
           (fun d ->
              let n = Gad.Marshal.dtype_name d
              and t = Gad.Marshal.c_type d in
              Printf.sprintf "xp_status s_id_%s(%s x, %s *out, xp_error **err);\n" n t t)
           Gad.Marshal.all_dtypes)
  in
  write "xp_all.h" prototypes;
  (* R's own headers are not -pedantic clean, so only -Wall -Wextra apply *)
  let r_flags = String.trim (run_capture "R CMD config --cppflags") in
  let abi = Filename.quote "../../../../../support/abi" in
  let runtime = Filename.quote "../../../../../support/import/r" in
  ignore
    (run_capture
       (Printf.sprintf
          "cc -std=c99 -Wall -Wextra -Wno-cast-function-type -Werror -fsyntax-only %s -I%s -I%s \
           -I%s %s 2>&1"
          r_flags
          abi
          runtime
          dir
          (Filename.concat dir "shim.c")));
  ignore (Sys.command ("rm -rf " ^ Filename.quote dir))
;;
