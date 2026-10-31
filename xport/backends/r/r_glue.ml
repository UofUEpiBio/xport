open R_names
open Gad

let has_receiver f =
  match Function.kind f with
  | Free | Ctor _ | ToValue _ | FromValue _ -> false
  | Dtor _ | Method _ | Getter _ | Setter _ | ToValueMethod _ -> true
;;

let is_handle ty =
  match R_kind.kind ty with
  | Handle _ -> true
  | _ -> false
;;

let is_callback ty =
  match R_kind.kind ty with
  | Callback _ -> true
  | _ -> false
;;

let has_holder ty = is_handle ty || is_callback ty

let is_unit ty =
  match R_kind.kind ty with
  | Unit -> true
  | _ -> false
;;

let needs_release ty =
  match R_kind.kind ty with
  | String | Struct _ | Optional _ | Variant _ | Tuple _ | Array _ | Accessor _ -> true
  | Unit | Scalar _ | Enum _ | Handle _ | Callback _ | Pointer _ -> false
;;

let indexed f = List.mapi (fun i (p : param) -> i, p) (Function.params f)
let takes_input (p : param) = p.dir <> Out
let gives_output (p : param) = p.dir <> In
let r_inputs f = List.filter (fun (_, p) -> takes_input p) (indexed f)

type part =
  { label : string
  ; var : string
  ; use : type_use
  ; is_result : bool
  }

let parts f =
  let ret = Function.ret f in
  let result =
    if is_unit ret.ty
    then []
    else [ { label = "result"; var = "out"; use = ret; is_result = true } ]
  in
  result
  @ List.filter_map
      (fun (i, (p : param)) ->
         if gives_output p
         then Some { label = p.name; var = Printf.sprintf "out%d" i; use = p.ty; is_result = false }
         else None)
      (indexed f)
;;

let has_outputs f = List.exists (fun (_, p) -> gives_output p) (indexed f)
let boxed f = List.exists (fun part -> needs_release part.use.ty) (parts f)

let keep_alive f =
  match (Function.ret f).access.own with
  | Borrowed Self -> "arg0"
  | Borrowed (Param n) -> Printf.sprintf "arg%d" n
  | Owned | Shared | Weak | Borrowed (Static | Unknown) -> "R_NilValue"
;;

let snapshots f =
  let ret = Function.ret f in
  match has_outputs f, R_kind.kind ret.ty, Policy.transfer ~stable_storage:true ret with
  | false, Array (element, _), View { write_through = false } -> R_kind.kind element = Scalar F64
  | _ -> false
;;

let borrows_collection (use : type_use) =
  R_kind.handle_collection use.ty <> None
  &&
  match use.access.own with
  | Borrowed (Self | Param _) -> true
  | _ -> false
;;

let convert part ~fn ~handle ~parent ~value =
  if has_holder part.use.ty
  then handle
  else if part.is_result && borrows_collection part.use
  then
    Printf.sprintf
      "xp_r_ret_%s_with_parent(%s, %s, %s, %d)"
      (R_types.helper part.use.ty)
      value
      fn
      parent
      (if part.use.access.writable then 0 else 1)
  else R_types.ret_call part.use.ty value fn
;;

let check_constraint b ~indent ~ty ~value ~label ~input (item : constraint_fact) =
  let kind = Type.kind ty in
  let literal value = Option.get (Constraint.literal kind value) in
  let length () =
    match kind with
    | String -> value ^ ".len"
    | Array (element, _) ->
      let dtype =
        match Type.kind element with
        | Scalar d -> "XP_" ^ String.uppercase_ascii (Marshal.dtype_name d)
        | _ -> "XP_RECORD"
      in
      Printf.sprintf "xp_r_array_size(%s, %s, fn)" value dtype
    | Accessor _ -> Printf.sprintf "xp_r_accessor_size(%s, fn)" value
    | _ -> assert false
  in
  let number =
    match kind with
    | Scalar (U8 | U16 | U32 | U64) -> "(uint64_t)" ^ value
    | Scalar (I8 | I16 | I32 | I64) | Enum _ -> "(int64_t)" ^ value
    | _ -> value
  in
  let equal allowed =
    match kind with
    | String ->
      let size = String.length allowed in
      if size = 0
      then value ^ ".len == 0"
      else
        Printf.sprintf
          "(%s.len == %d && memcmp(%s.data, %s, %d) == 0)"
          value
          size
          value
          (c_string allowed)
          size
    | _ -> number ^ " == " ^ literal allowed
  in
  let pass, setup =
    match item.test with
    | Min n -> number ^ " >= " ^ literal n, None
    | Max n -> number ^ " <= " ^ literal n, None
    | OneOf allowed -> String.concat " || " (List.map equal allowed), None
    | Finite -> "isfinite(" ^ value ^ ")", None
    | NonNull ->
      ( (value
         ^
         match kind with
         | Optional _ -> ".has_value != 0"
         | _ -> ".fn != NULL")
      , None )
    | NonEmpty -> length () ^ " != 0", None
    | Length (low, high) ->
      let lo = Option.get (Constraint.unsigned_literal low) in
      let hi = Option.get (Constraint.unsigned_literal high) in
      let test =
        if lo = hi
        then "length == " ^ lo
        else if low = "0"
        then "length <= " ^ hi
        else "length >= " ^ lo ^ " && length <= " ^ hi
      in
      test, Some ("size_t length = " ^ length () ^ ";")
  in
  let reason = c_string ("violates " ^ item.why.because) in
  let error =
    if input
    then Printf.sprintf "xp_r_argument_error(fn, %s, %s);" (c_string label) reason
    else
      Printf.sprintf
        "xp_r_result_error(fn, %s);"
        (c_string (label ^ " " ^ "violates " ^ item.why.because))
  in
  let line indent text = Buffer.add_string b (indent ^ text ^ "\n") in
  match setup with
  | None -> line indent (Printf.sprintf "if (!(%s)) %s" pass error)
  | Some setup ->
    let inner = indent ^ "\t" in
    line indent "{";
    line inner setup;
    line inner (Printf.sprintf "if (!(%s)) %s" pass error);
    line indent "}"
;;

let check_output b ~indent ~var part =
  let value = var part.var in
  List.iter
    (check_constraint b ~indent ~ty:part.use.ty ~value ~label:part.label ~input:false)
    part.use.constraints
;;

let build_result b f ~indent ~fn ~handle ~parent ~var ~protected =
  let p fmt = Printf.ksprintf (fun s -> Buffer.add_string b (indent ^ s)) fmt in
  let ps = parts f in
  List.iter (check_output b ~indent ~var) ps;
  match ps with
  | [] -> p "return R_NilValue;\n"
  | [ one ] when one.is_result && not (has_outputs f) ->
    p "return %s;\n" (convert one ~fn ~handle ~parent ~value:(var one.var))
  | ps ->
    p
      "static const char *const names[] = {%s};\n"
      (String.concat ", " (List.map (fun x -> c_string x.label) ps));
    p "SEXP list = PROTECT(xp_r_alloc_list(%d, names));\n" (List.length ps);
    List.iteri
      (fun i part ->
         p
           "SET_VECTOR_ELT(list, %d, %s);\n"
           i
           (convert part ~fn ~handle ~parent ~value:(var part.var)))
      ps;
    p "UNPROTECT(%d);\n" (1 + protected);
    p "return list;\n"
;;

let formals f =
  match r_inputs f with
  | [] -> "void"
  | ins -> String.concat ", " (List.map (fun (i, _) -> Printf.sprintf "SEXP arg%d" i) ins)
;;

let function_glue b ~has_callbacks ~snapshot f =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let name = c_function f in
  let ps = parts f in
  let boxed = boxed f in
  let handle_class =
    match R_kind.kind (Function.ret f).ty with
    | Handle c -> Some c
    | _ -> None
  in
  let callback_result = is_callback (Function.ret f).ty in
  let protected_result = handle_class <> None || callback_result in
  let callback_args =
    List.filter_map
      (fun (i, (p : param)) ->
         match R_kind.kind p.ty.ty with
         | Callback _ -> Some i
         | _ -> None)
      (r_inputs f)
  in
  Buffer.add_string
    b
    {%string|SEXP
%{name}(%{formals f})
{
|};
  (* fn names the function in messages, only declared when a conversion uses it *)
  if
    r_inputs f <> []
    || List.exists (fun part -> (not (has_holder part.use.ty)) || part.use.constraints <> []) ps
  then p "\tconst char *fn = %s;\n" (c_string (function_label f));
  List.iter
    (fun (i, (pa : param)) ->
       if takes_input pa
       then (
         if is_handle pa.ty.ty
         then (
           let nullable = if pa.ty.access.nullable then 1 else 0 in
           Buffer.add_string
             b
             [%string
               "\txp_handle v%{i#Int} = xp_r_arg_handle(arg%{i#Int}, %{nullable#Int}, fn, \
                %{c_string pa.name});\n"])
         else (
           match R_kind.kind pa.ty.ty with
           | Callback _ ->
             p
               "\tSEXP callback%d = PROTECT(xp_r_prepare_callback_argument(arg%d, fn, %s));\n"
               i
               i
               (c_string pa.name);
             p
               "\txp_callback v%d = xp_r_callback_argument(callback%d, %s);\n"
               i
               i
               (R_types.callback_trampoline pa.ty.ty)
           | Array _ ->
             p
               "\txp_r_array_storage metadata%d = {0, 0, %d};\n"
               i
               (if pa.dir = In && not pa.ty.access.writable then 1 else 0);
             Buffer.add_string
               b
               [%string
                 "\txp_array v%{i#Int} = xp_r_arg_%{R_types.helper \
                  pa.ty.ty}_with_storage(arg%{i#Int}, fn, %{c_string pa.name}, &metadata%{i#Int});\n"]
           | _ ->
             let arg = Printf.sprintf "arg%d" i in
             let converted = R_types.arg_call pa.ty.ty arg "fn" (c_string pa.name) in
             Buffer.add_string b [%string "\t%{Type.c_name pa.ty.ty} v%{i#Int} = %{converted};\n"]);
         let value = Printf.sprintf "v%d" i in
         List.iter
           (check_constraint b ~indent:"\t" ~ty:pa.ty.ty ~value ~label:pa.name ~input:true)
           pa.ty.constraints))
    (indexed f);
  List.iter
    (fun part ->
       Buffer.add_string
         b
         {%string|	%{Type.c_name part.use.ty} %{part.var};
	memset(&%{part.var}, 0, sizeof %{part.var});
|})
    ps;
  if boxed then p "\txp_release release = { NULL, NULL };\n";
  if snapshot then p "\tSEXP snapshot = PROTECT(xp_r_prepare_snapshot(%s));\n" (keep_alive f);
  Option.iter
    (fun c ->
       Buffer.add_string
         b
         [%string
           "\tSEXP handle = PROTECT(xp_r_prepare_handle(&%{Class.type_symbol c}, %{keep_alive f}, \
            %{finalizer c}));\n"];
       if not (Function.ret f).access.writable then p "\txp_r_mark_read_only(handle);\n")
    handle_class;
  if callback_result
  then
    p
      "\tSEXP handle = PROTECT(xp_r_prepare_callback_result(%s));\n"
      (R_types.callback_tag (Function.ret f).ty);
  p "\txp_error *err = NULL;\n";
  let args =
    List.filter_map
      (fun (i, pa) -> if takes_input pa then Some (Printf.sprintf "v%d" i) else None)
      (indexed f)
    @ List.map (fun part -> "&" ^ part.var) ps
    @ (if boxed then [ "&release" ] else [])
    @ [ "&err" ]
  in
  p "\txp_status status = %s(%s);\n" (Function.shim_symbol f) (String.concat ", " args);
  List.iter
    (fun i ->
       p "\tif (callback%d != R_NilValue) xp_r_finalize_callback_argument(callback%d);\n" i i)
    callback_args;
  if has_callbacks then p "\txp_r_drain_callbacks();\n";
  p
    {|	if (status != XP_OK) {
		xp_r_raise_shim_error(status, err);
	}
|};
  Option.iter
    (fun _ ->
       p
         "\tR_SetExternalPtrAddr(handle, out.ptr);\n\
          \tif (out.ptr == NULL) {\n\
          \t\thandle = R_NilValue;\n\
          \t}\n")
    handle_class;
  let callback_count = List.length callback_args in
  if callback_result
  then
    p
      "\t*xp_r_callback_result(handle, %s) = out;\n\
       \tif (out.fn == NULL) {\n\
       \t\thandle = R_NilValue;\n\
       \t}\n"
      (R_types.callback_tag (Function.ret f).ty);
  if snapshot
  then
    if (Function.ret f).constraints = []
    then
      p
        "\tSEXP result = xp_r_new_snapshot(xp_r_snapshot_class, snapshot, out, release, fn);\n\
         \tUNPROTECT(%d);\n\
         \treturn result;\n"
        (callback_count + 1)
    else (
      p
        "\tSEXP result = PROTECT(xp_r_new_snapshot(xp_r_snapshot_class, snapshot, out, release, \
         fn));\n";
      List.iter (check_output b ~indent:"\t" ~var:Fun.id) ps;
      p "\tUNPROTECT(%d);\n\treturn result;\n" (callback_count + 2))
  else if boxed
  then (
    (* the conversion runs in a thunk, so the shim's memory is released even if R signals an error *)
    p "\tstruct xp_r_call_%s ctx;\n" name;
    p "\tctx.fn = %s;\n" (c_string (function_label f));
    if borrows_collection (Function.ret f) then p "\tctx.parent = %s;\n" (keep_alive f);
    List.iter
      (fun part ->
         if has_holder part.use.ty then p "\tctx.handle = handle;\n";
         if (not (has_holder part.use.ty)) || part.use.constraints <> []
         then p "\tctx.%s = %s;\n" part.var part.var)
      ps;
    if not protected_result
    then (
      if callback_count > 0 then p "\tUNPROTECT(%d);\n" callback_count;
      p "\treturn xp_r_convert_then_release(xp_r_convert_%s, &ctx, release);\n" name)
    else
      p
        "\tSEXP result = xp_r_convert_then_release(xp_r_convert_%s, &ctx, release);\n\
         \tUNPROTECT(%d);\n\
         \treturn result;\n"
        name
        (callback_count + 1))
  else if protected_result && not (has_outputs f)
  then (
    List.iter (check_output b ~indent:"\t" ~var:Fun.id) ps;
    p "\tUNPROTECT(%d);\n\treturn handle;\n" (callback_count + 1))
  else (
    if callback_count > 0 && not (has_outputs f) then p "\tUNPROTECT(%d);\n" callback_count;
    build_result
      b
      f
      ~indent:"\t"
      ~fn:"fn"
      ~handle:"handle"
      ~parent:"R_NilValue"
      ~var:(fun v -> v)
      ~protected:(callback_count + if protected_result then 1 else 0));
  p "}\n\n"
;;

let conversion_thunk b f =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let name = c_function f in
  p "struct xp_r_call_%s {\n\tconst char *fn;\n" name;
  let parent = if borrows_collection (Function.ret f) then "c->parent" else "R_NilValue" in
  if parent <> "R_NilValue" then p "\tSEXP parent;\n";
  List.iter
    (fun part ->
       if has_holder part.use.ty then p "\tSEXP handle;\n";
       if (not (has_holder part.use.ty)) || part.use.constraints <> []
       then p "\t%s %s;\n" (Type.c_name part.use.ty) part.var)
    (parts f);
  p "};\n\n";
  p
    {|static SEXP
xp_r_convert_%s(void *data)
{
|}
    name;
  p "\tstruct xp_r_call_%s *c = (struct xp_r_call_%s *)data;\n" name name;
  p "\tconst char *fn = c->fn;\n\t(void)fn;\n";
  build_result
    b
    f
    ~indent:"\t"
    ~fn:"fn"
    ~handle:"c->handle"
    ~parent
    ~var:(fun v -> "c->" ^ v)
    ~protected:0;
  p "}\n\n"
;;

let release_glue b ~has_callbacks c =
  let drain = if has_callbacks then "\txp_r_drain_callbacks();\n" else "" in
  let release = Class.release c in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static void
%{finalizer c}(SEXP x)
{
	xp_r_release_handle(x, &%{Class.type_symbol c}, %{Function.shim_symbol release}, 0);
%{drain}}

|};
  Buffer.add_string
    b
    {%string|SEXP
%{c_function release}(SEXP arg0)
{
	xp_r_release_handle(arg0, &%{Class.type_symbol c}, %{Function.shim_symbol release}, 1);
%{drain}	return R_NilValue;
}

|}
;;

let registration b ~library ~routines ~has_snapshots =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  p "static const R_CallMethodDef xp_r_calls[] = {\n";
  List.iter
    (fun (name, n) ->
       Buffer.add_string b [%string "\t{%{c_string name}, (DL_FUNC)&%{name}, %{n#Int}},\n"])
    routines;
  p "\t{NULL, NULL, 0},\n};\n\n";
  p
    "void\n\
     R_init_%s(DllInfo *dll)\n\
     {\n\
     \tR_registerRoutines(dll, NULL, xp_r_calls, NULL, NULL);\n\
     \tR_useDynamicSymbols(dll, FALSE);\n\
     %s}\n"
    (c_identifier library)
    (if has_snapshots
     then
       Printf.sprintf
         "\txp_r_snapshot_class = xp_r_register_snapshot(%s, dll);\n"
         (c_string library)
     else "")
;;

let generate ~library ~shim_header ~types ~functions ~classes ~structs =
  let b = Buffer.create 4096 in
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  p "/* Generated by xport, do not edit. */\n";
  p
    {|#include <R_ext/Rdynload.h>

#include "xport_r.h"
#include %s

|}
    (c_string shim_header);
  let has_snapshots = List.exists snapshots functions in
  let has_callbacks =
    List.exists
      (fun ty ->
         match R_kind.kind ty with
         | Callback _ -> true
         | _ -> false)
      types
  in
  if has_snapshots then p "static R_altrep_class_t xp_r_snapshot_class;\n\n";
  let s3_class s =
    if List.exists (fun (record, _) -> Struct.equal record s) structs
    then Some (s3_class ~library s)
    else None
  in
  let callback_handles ty =
    match R_kind.kind ty with
    | Callback (ret, args) ->
      List.filter_map
        (fun ty ->
           match R_kind.kind ty with
           | Handle cls -> Some cls
           | _ -> None)
        (ret :: args)
    | Handle cls when Type.c_name ty = "xp_value_handle" -> [ cls ]
    | _ -> []
  in
  List.filter_map R_kind.handle_collection types @ List.concat_map callback_handles types
  |> List.map finalizer
  |> List.sort_uniq String.compare
  |> List.iter (fun name -> p "static void %s(SEXP);\n" name);
  R_types.emit b ~s3_class types;
  List.iter (release_glue b ~has_callbacks) classes;
  List.iter
    (fun f ->
       let snapshot = snapshots f in
       if boxed f && not snapshot then conversion_thunk b f;
       function_glue b ~has_callbacks ~snapshot f)
    functions;
  let routines =
    List.map (fun f -> c_function f, List.length (r_inputs f)) functions
    @ List.map (fun c -> c_function (Class.release c), 1) classes
    @ List.map (fun (_, ty) -> R_types.struct_constructor ty, 1) structs
    @ List.filter_map
        (fun ty ->
           match R_kind.kind ty with
           | Callback (_, args) when type_problem ty = None ->
             Some (R_types.callback_invoke ty, 1 + List.length args)
           | _ -> None)
        types
  in
  registration b ~library ~routines ~has_snapshots;
  Buffer.contents b
;;
