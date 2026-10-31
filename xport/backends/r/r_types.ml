module M = Gad.Marshal
open R_names
open Gad

let rec helper ty =
  match R_kind.kind ty with
  | Scalar d -> M.dtype_name d
  | String -> "str"
  | Enum e -> "enum_" ^ c_identifier (r_object (Enum.scope e) (Enum.name e))
  | Optional t when R_kind.callback_inout ty <> None -> "inout_" ^ helper t
  | Struct _ | Optional _ | Variant _ | Tuple _ -> c_identifier (Type.c_name ty)
  | Array (t, extent) ->
    "array_"
    ^ helper t
    ^
      (match extent with
      | None -> "_dynamic"
      | Some n -> "_fixed" ^ string_of_int n)
  | Accessor t ->
    (match R_kind.kind t with
     | Handle c -> "handle_accessor_" ^ c_identifier (r_class c)
     | _ -> "accessor_" ^ helper t)
  | Callback (ret, args) ->
    let result =
      match R_kind.kind ret with
      | Unit -> "void"
      | _ -> helper ret
    in
    String.concat "_" ("callback" :: result :: List.map helper args)
  | Handle cls when Type.c_name ty = "xp_callback_handle" ->
    "callback_handle_" ^ c_identifier (r_class cls)
  | Handle cls when Type.c_name ty = "xp_callback_borrowed" ->
    "callback_borrowed_" ^ c_identifier (r_class cls)
  | Handle cls when Type.c_name ty = "xp_value_handle" ->
    "value_handle_" ^ c_identifier (r_class cls)
  | Unit | Handle _ -> invalid_arg "R_types.helper: not a value type"
  | Pointer _ -> invalid_arg "R_types.helper: a pointer is viewed through R_kind"
;;

let arg_call ty x fn label = [%string "xp_r_arg_%{helper ty}(%{x}, %{fn}, %{label})"]
let ret_call ty v fn = [%string "xp_r_ret_%{helper ty}(%{v}, %{fn})"]

let na_capable ty =
  match R_kind.kind ty with
  | Scalar _ | String | Enum _ -> true
  | _ -> false
;;

let na_value ty =
  match R_kind.kind ty with
  | Scalar d ->
    (match (M.result d).native with
     | M.Logical -> "Rf_ScalarLogical(NA_LOGICAL)"
     | Int32 -> "Rf_ScalarInteger(NA_INTEGER)"
     | Float64 -> "Rf_ScalarReal(NA_REAL)")
  | String | Enum _ -> "Rf_ScalarString(NA_STRING)"
  | _ -> "R_NilValue"
;;

let int_lit n = if n < 0 then Printf.sprintf "(%dLL)" n else Printf.sprintf "%dLL" n

let range_test { M.lo; hi } v =
  [%string "(uint64_t)((int64_t)%{v} - %{int_lit lo}) <= (uint64_t)(%{int_lit hi} - %{int_lit lo})"]
;;

let native_kinds =
  [ M.Float64, "REALSXP", "double v = REAL(x)[0];", "R_IsNA(v)"
  ; M.Int32, "INTSXP", "int v = INTEGER(x)[0];", "v == NA_INTEGER"
  ; M.Logical, "LGLSXP", "int v = LOGICAL(x)[0];", "v == NA_LOGICAL"
  ]
;;

let expected_description d =
  match M.integer_range d with
  | Some { lo; hi } -> Printf.sprintf "a whole number between %d and %d" lo hi
  | None -> if d = Bool then "TRUE or FALSE" else "a number"
;;

let cell_code ?(store = fun value -> "return " ^ value ^ ";") d cell =
  let ct = M.c_type d in
  let value = if d = Bool then "(uint8_t)(v != 0)" else Printf.sprintf "(%s)v" ct in
  let bad what = Printf.sprintf "xp_r_argument_error(fn, arg, %s);" (c_string what) in
  match cell with
  | M.Identity | Widen -> [ store value ]
  | Check_int r ->
    [ Printf.sprintf "if (!(%s)) {" (range_test r "v")
    ; "\t"
      ^ bad ("must be a whole number between " ^ string_of_int r.lo ^ " and " ^ string_of_int r.hi)
    ; "}"
    ; store value
    ]
  | Float_to_int r ->
    [ Printf.sprintf "if (!(v >= %d.0 && v <= %d.0 && v == (double)(int64_t)v)) {" r.lo r.hi
    ; "\t"
      ^ bad ("must be a whole number between " ^ string_of_int r.lo ^ " and " ^ string_of_int r.hi)
    ; "}"
    ; store value
    ]
  | Check_float32 ->
    [ "if (isfinite(v) && fabs(v) > FLT_MAX) {"
    ; "\t" ^ bad "is too large for a 32-bit float"
    ; "}"
    ; store value
    ]
  | Reject -> []
;;

let scalar_arg b d =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static %{M.c_type d}
xp_r_arg_%{M.dtype_name d}(SEXP x, const char *fn, const char *arg)
{
|};
  p "\txp_r_check_scalar(x, fn, arg);\n\tswitch (TYPEOF(x)) {\n";
  List.iter
    (fun (native, sexp_type, load, is_na) ->
       match M.argument native d with
       | M.Reject -> ()
       | cell ->
         Buffer.add_string
           b
           {%string|	case %{sexp_type}: {
		%{load}
		if (%{is_na}) {
			xp_r_argument_error(fn, arg, "must not be NA");
		}
|};
         List.iter (fun l -> p "\t\t%s\n" l) (cell_code d cell);
         p "\t}\n")
    native_kinds;
  p
    {|	default:
		xp_r_wrong_kind(x, fn, arg, %s);
	}
	return 0; /* not reached */
}

|}
    (c_string (expected_description d))
;;

let scalar_ret b d =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let plan = M.result d in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{M.dtype_name d}(%{M.c_type d} v, const char *fn)
{
|};
  (match plan.check with
   | Some r ->
     let message =
       c_string (Printf.sprintf "is outside the range R represents exactly (%d to %d)" r.lo r.hi)
     in
     Buffer.add_string
       b
       {%string|	if (!(%{range_test r "v"})) {
		xp_r_result_error(fn, %{message});
	}
|}
   | None -> p "\t(void)fn;\n");
  (match plan.native with
   | M.Logical -> p "\treturn Rf_ScalarLogical(v != 0);\n"
   | Int32 -> p "\treturn Rf_ScalarInteger((int)v);\n"
   | Float64 -> p "\treturn Rf_ScalarReal((double)v);\n");
  p "}\n\n"
;;

let enum_helpers b e =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let table = enum_table e
  and n = List.length (Enum.enumerators e) in
  let name = c_identifier (r_object (Enum.scope e) (Enum.name e)) in
  p "XP_R_UNUSED static const xp_r_enumerator %s[] = {\n" table;
  List.iter
    (fun (en : enumerator) -> p "\t{%s, %s},\n" (c_string en.name) (int_lit en.value))
    (Enum.enumerators e);
  p "\t{NULL, 0},\n};\n\n";
  p
    {|XP_R_UNUSED static int64_t
xp_r_arg_enum_%s(SEXP x, const char *fn, const char *arg)
{
|}
    name;
  Buffer.add_string
    b
    {%string|	return xp_r_arg_enum(x, %{table}, %{n#Int}, fn, arg);
}

|};
  p
    {|XP_R_UNUSED static SEXP
xp_r_ret_enum_%s(int64_t v, const char *fn)
{
|}
    name;
  Buffer.add_string
    b
    {%string|	return xp_r_ret_enum(v, %{table}, %{n#Int}, fn);
}

|}
;;

let struct_constructor ty = "xp_r_new_" ^ helper ty

let struct_helpers b ~s3_class ty s =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let c = Type.c_name ty
  and h = helper ty in
  let fields = Struct.fields s in
  let n = List.length fields in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static %{c}
xp_r_arg_%{h}(SEXP x, const char *fn, const char *arg)
{
|};
  p "\t%s v;\n" c;
  if n > 0 then p "\tchar label[256];\n";
  p "\tmemset(&v, 0, sizeof v);\n\txp_r_check_list(x, %d, fn, arg);\n" n;
  List.iter
    (fun (f : field) ->
       p "\tsnprintf(label, sizeof label, \"%%s$%%s\", arg, %s);\n" (c_string f.name);
       p
         "\tv.%s = %s;\n"
         f.name
         (arg_call
            f.ty
            (Printf.sprintf "xp_r_field(x, %s, fn, arg)" (c_string f.name))
            "fn"
            "label"))
    fields;
  p "\treturn v;\n}\n\n";
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{h}(%{c} v, const char *fn)
{
|};
  p
    "\tstatic const char *const names[] = {%s};\n"
    (String.concat
       ", "
       (List.map (fun (f : field) -> c_string f.name) fields @ if n = 0 then [ "NULL" ] else []));
  p "\tSEXP out = PROTECT(xp_r_alloc_list(%d, names));\n" n;
  List.iteri
    (fun i (f : field) ->
       p "\tSET_VECTOR_ELT(out, %d, %s);\n" i (ret_call f.ty ("v." ^ f.name) "fn"))
    fields;
  if n = 0 then p "\t(void)v;\n\t(void)fn;\n";
  Option.iter
    (fun cls ->
       p
         {|	SEXP cls = PROTECT(Rf_mkString(%s));
	Rf_setAttrib(out, R_ClassSymbol, cls);
	UNPROTECT(1);
|}
         (c_string cls))
    s3_class;
  p
    {|	UNPROTECT(1);
	return out;
}

|};
  Option.iter
    (fun _ ->
       Buffer.add_string
         b
         {%string|static SEXP
%{struct_constructor ty}(SEXP x)
{
	const char *fn = %{c_string (r_struct s)};
	%{c} value = %{arg_call ty "x" "fn" "\"fields\""};
	return %{ret_call ty "value" "fn"};
}

|})
    s3_class
;;

let tuple_helpers b ty elements =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let c = Type.c_name ty
  and h = helper ty in
  let n = List.length elements in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static %{c}
xp_r_arg_%{h}(SEXP x, const char *fn, const char *arg)
{
|};
  p "\t%s v;\n" c;
  if n > 0 then p "\tchar label[256];\n";
  p "\tmemset(&v, 0, sizeof v);\n\txp_r_check_list(x, %d, fn, arg);\n" n;
  List.iteri
    (fun i t ->
       p "\tsnprintf(label, sizeof label, \"%%s[[%%d]]\", arg, %d);\n" (i + 1);
       p "\tv.e%d = %s;\n" i (arg_call t (Printf.sprintf "VECTOR_ELT(x, %d)" i) "fn" "label"))
    elements;
  p "\treturn v;\n}\n\n";
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{h}(%{c} v, const char *fn)
{
|};
  if n = 0 then p "\t(void)v;\n\t(void)fn;\n";
  p "\tSEXP out = PROTECT(xp_r_alloc_list(%d, NULL));\n" n;
  List.iteri
    (fun i t -> p "\tSET_VECTOR_ELT(out, %d, %s);\n" i (ret_call t (Printf.sprintf "v.e%d" i) "fn"))
    elements;
  p
    {|	UNPROTECT(1);
	return out;
}

|}
;;

let optional_helpers b ty elem =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let c = Type.c_name ty
  and h = helper ty in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static %{c}
xp_r_arg_%{h}(SEXP x, const char *fn, const char *arg)
{
|};
  p "\t%s v;\n\tmemset(&v, 0, sizeof v);\n" c;
  p
    {|	if (x == R_NilValue%s) {
		return v;
	}
|}
    (if na_capable elem then " || xp_r_is_na_scalar(x)" else "");
  p
    {|	v.has_value = 1;
	v.value = %s;
	return v;
}

|}
    (arg_call elem "x" "fn" "arg");
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{h}(%{c} v, const char *fn)
{
|};
  p
    {|	if (!v.has_value) {
		return %s;
	}
|}
    (na_value elem);
  p "\treturn %s;\n}\n\n" (ret_call elem "v.value" "fn")
;;

let tagged_variant_helpers b ty alternatives =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let c = Type.c_name ty
  and h = helper ty in
  p
    {|XP_R_UNUSED static %s
xp_r_arg_%s(SEXP x, const char *fn, const char *arg)
{
	%s v = { 0 };
	xp_r_check_list(x, 2, fn, arg);
	SEXP tag = xp_r_field(x, "index", fn, arg);
	SEXP value = xp_r_field(x, "value", fn, arg);
	if (TYPEOF(tag) == INTSXP && XLENGTH(tag) == 1) {
		switch (INTEGER(tag)[0]) {
|}
    c
    h
    c;
  List.iteri
    (fun i t ->
       p
         "\t\tcase %d:\n\t\t\tv.index = %d;\n\t\t\tv.value.v%d = %s;\n\t\t\treturn v;\n"
         (i + 1)
         i
         i
         (arg_call t "value" "fn" "arg"))
    alternatives;
  p
    {|		}
	}
	xp_r_argument_error(fn, arg, "variant index must be a one-based integer identifying an alternative");
	return v; /* not reached */
}

XP_R_UNUSED static SEXP
xp_r_ret_%s(%s v, const char *fn)
{
	static const char *const names[] = { "index", "value" };
	SEXP out = PROTECT(xp_r_alloc_list(2, names));
	switch (v.index) {
|}
    h
    c;
  List.iteri
    (fun i t ->
       p
         "\tcase %d:\n\t\tSET_VECTOR_ELT(out, 1, %s);\n\t\tbreak;\n"
         i
         (ret_call t (Printf.sprintf "v.value.v%d" i) "fn"))
    alternatives;
  p
    {|	default:
		xp_r_result_error(fn, "is a variant with no valid alternative");
	}
	SET_VECTOR_ELT(out, 0, Rf_ScalarInteger(v.index + 1));
	UNPROTECT(1);
	return out;
}

|}
;;

let variant_helpers b ty alternatives =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let c = Type.c_name ty
  and h = helper ty in
  let indexed = List.mapi (fun i t -> i, t, class_of t) alternatives in
  let alt cls =
    List.find_map (fun (i, t, c) -> if c = Some cls then Some (i, t) else None) indexed
  in
  let take indent (i, t) =
    let pad = String.make indent '\t' in
    {%string|%{pad}v.index = %{i#Int};
%{pad}v.value.v%{i#Int} = %{arg_call t "x" "fn" "arg"};
%{pad}return v;
|}
  in
  let case sexp choices =
    match List.find_map alt choices with
    | Some a ->
      Buffer.add_string
        b
        {%string|	case %{sexp}:
%{take 2 a}|}
    | None -> ()
  in
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static %{c}
xp_r_arg_%{h}(SEXP x, const char *fn, const char *arg)
{
	%{c} v;
	memset(&v, 0, sizeof v);
|};
  p "\tswitch (TYPEOF(x)) {\n";
  case "LGLSXP" [ Lgl ];
  case "INTSXP" [ Int; Dbl ];
  case "REALSXP" [ Dbl; Int ];
  case "STRSXP" [ Chr ];
  (match alt List_struct, alt List_tuple with
   | Some s, Some t ->
     Buffer.add_string
       b
       {%string|	case VECSXP:
		if (Rf_getAttrib(x, R_NamesSymbol) != R_NilValue) {
%{take 3 s}		}
%{take 2 t}|}
   | Some a, None | None, Some a -> p "\tcase VECSXP:\n%s" (take 2 a)
   | None, None -> ());
  let expected =
    String.concat " or " (List.filter_map (fun (_, _, c) -> Option.map class_name c) indexed)
  in
  p
    {|	default:
		break;
	}
	xp_r_wrong_kind(x, fn, arg, %s);
	return v; /* not reached */
}

|}
    (c_string expected);
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{h}(%{c} v, const char *fn)
{
	switch (v.index) {
|};
  List.iteri
    (fun i t ->
       Buffer.add_string
         b
         {%string|	case %{i#Int}:
		return %{ret_call t (Printf.sprintf "v.value.v%d" i) "fn"};
|})
    alternatives;
  p
    {|	default:
		break;
	}
	xp_r_result_error(fn, "is a variant with no valid alternative");
	return R_NilValue; /* not reached */
}

|}
;;

let vector_kind t =
  match R_kind.kind t with
  | Scalar d ->
    (match (M.result d).native with
     | Logical -> "LGLSXP", "LOGICAL"
     | Int32 -> "INTSXP", "INTEGER"
     | Float64 -> "REALSXP", "REAL")
  | String | Enum _ -> "STRSXP", ""
  | _ -> "VECSXP", ""
;;

let collection_range { M.lo; hi } value =
  [%string
    "((uint64_t)%{value} - (uint64_t)%{int_lit lo}) <= (uint64_t)(%{int_lit hi} - %{int_lit lo})"]
;;

let collection_helpers b ty elem extent ~accessor =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let ct = Type.c_name ty
  and ec = Type.c_name elem
  and name = helper ty in
  let kind, storage = vector_kind elem in
  let dtype =
    match R_kind.kind elem with
    | Scalar d -> "XP_" ^ String.uppercase_ascii (M.dtype_name d)
    | _ -> "XP_RECORD"
  in
  let matrix =
    match R_kind.kind elem with
    | Array (inner, _) when fst (vector_kind inner) <> "VECSXP" -> true
    | _ -> false
  in
  if accessor
  then (
    p
      {|static xp_status
xp_r_size_%s(void *ctx, size_t *out, xp_error **err)
{
|}
      name;
    p "\treturn xp_r_collection_size(ctx, out, err);\n}\n\n";
    p
      {|static xp_status
xp_r_get_%s(void *ctx, size_t i, void *out, xp_error **err)
{
|}
      name;
    p "\treturn xp_r_collection_get(ctx, i, out, err, sizeof(%s));\n}\n\n" ec);
  let input_helper = "xp_r_arg_" ^ name in
  if accessor
  then
    Buffer.add_string
      b
      {%string|XP_R_UNUSED static %{ct}
%{input_helper}(SEXP x, const char *fn, const char *arg)
{
|}
  else
    Buffer.add_string
      b
      {%string|XP_R_UNUSED static %{ct}
%{input_helper}_with_storage(SEXP x, const char *fn, const char *arg, xp_r_array_storage *metadata)
{
|};
  if matrix then p "\tx = PROTECT(xp_r_matrix_rows(x, fn, arg));\n";
  p "\tR_xlen_t count = xp_r_collection_length(x, %s, fn, arg);\n" kind;
  Option.iter
    (fun n ->
       p "\tif ((size_t)count != %d) xp_r_argument_error(fn, arg, \"has the wrong extent\");\n" n)
    extent;
  if (not accessor) && R_kind.kind elem = Scalar F64
  then
    (* Only the wrapper can lend a rooted original argument. Recursive conversions and
       ALTREP values can produce storage with a shorter or less predictable lifetime. *)
    p
      {|	if (metadata != NULL && metadata->borrow && TYPEOF(x) == REALSXP && !ALTREP(x)) {
		const double *input = REAL_OR_NULL(x);
		if (input != NULL) {
			for (R_xlen_t i = 0; i < count; ++i) {
				double v = input[i];
				if (isnan(v) && R_IsNA(v)) xp_r_argument_error(fn, arg, "must not contain NA");
			}
			return xp_r_collection_array(input, (size_t)count, XP_F64, metadata);
		}
	}
|};
  p "\t%s *data = count == 0 ? NULL : (%s *)R_alloc((size_t)count, sizeof(*data));\n" ec ec;
  (match R_kind.kind elem with
   | Scalar d ->
     p "\tswitch (TYPEOF(x)) {\n";
     List.iter
       (fun (native, sexp_type, _, _) ->
          match M.argument native d with
          | M.Reject -> ()
          | cell ->
            let native_type, accessor, na =
              match native with
              | M.Logical -> "int", "LOGICAL", "v == NA_LOGICAL"
              | Int32 -> "int", "INTEGER", "v == NA_INTEGER"
              | Float64 -> "double", "REAL", "isnan(v) && R_IsNA(v)"
            in
            p "\tcase %s: {\n" sexp_type;
            p "\t\tconst %s *input = %s_OR_NULL(x);\n" native_type accessor;
            (match cell with
             | M.Check_int _ -> p "\t\tint low = INT_MAX, high = INT_MIN;\n"
             | _ -> ());
            let store value = "data[i] = " ^ value ^ ";" in
            let statements =
              match cell with
              | M.Check_int _ ->
                [ "low = v < low ? v : low;"
                ; "high = v > high ? v : high;"
                ; store ("(" ^ M.c_type d ^ ")v")
                ]
              | _ -> cell_code ~store d cell
            in
            let loop load =
              p "\t\t\tfor (R_xlen_t i = 0; i < count; ++i) {\n";
              p "\t\t\t\t%s v = %s;\n" native_type load;
              p "\t\t\t\tif (%s) xp_r_argument_error(fn, arg, \"must not contain NA\");\n" na;
              List.iter (fun line -> p "\t\t\t\t%s\n" line) statements;
              p "\t\t\t}\n"
            in
            p "\t\tif (input != NULL) {\n";
            loop "input[i]";
            p "\t\t} else {\n";
            loop (accessor ^ "_ELT(x, i)");
            p "\t\t}\n";
            (match cell with
             | M.Check_int r ->
               p "\t\tif (count != 0 && (low < %s || high > %s))\n" (int_lit r.lo) (int_lit r.hi);
               p
                 "\t\t\txp_r_argument_error(fn, arg, %s);\n"
                 (c_string
                    ("must contain only values between "
                     ^ string_of_int r.lo
                     ^ " and "
                     ^ string_of_int r.hi))
             | _ -> ());
            p "\t\tbreak;\n\t}\n")
       native_kinds;
     p
       {|	default:
		xp_r_wrong_kind(x, fn, arg, %s);
	}
|}
       (c_string (expected_description d))
   | _ ->
     p "\tfor (R_xlen_t i = 0; i < count; ++i) {\n";
     if kind = "STRSXP"
     then p "\t\tSEXP item = PROTECT(Rf_ScalarString(STRING_ELT(x, i)));\n"
     else p "\t\tSEXP item = PROTECT(VECTOR_ELT(x, i));\n";
     p "\t\tdata[i] = %s;\n" (arg_call elem "item" "fn" "arg");
     p "\t\tUNPROTECT(1);\n";
     p "\t}\n");
  if matrix then p "\tUNPROTECT(1);\n";
  if accessor
  then
    Buffer.add_string
      b
      {%string|	return (xp_accessor){xp_r_collection_buffer(data, (size_t)count), xp_r_size_%{name}, xp_r_get_%{name}, NULL, NULL, {NULL, NULL}};
}

|}
  else (
    p "\treturn xp_r_collection_array(data, (size_t)count, %s, metadata);\n}\n\n" dtype;
    Buffer.add_string
      b
      {%string|XP_R_UNUSED static %{ct}
%{input_helper}(SEXP x, const char *fn, const char *arg)
{
|};
    p "\treturn %s_with_storage(x, fn, arg, NULL);\n}\n\n" input_helper);
  Buffer.add_string
    b
    {%string|XP_R_UNUSED static SEXP
xp_r_ret_%{name}(%{ct} v, const char *fn)
{
|};
  if accessor
  then p "\tsize_t count = xp_r_accessor_size(v, fn);\n"
  else p "\tsize_t count = xp_r_array_size(v, %s, fn);\n" dtype;
  p "\tSEXP result = PROTECT(Rf_allocVector(%s, xp_r_result_length(count, fn)));\n" kind;
  (match R_kind.kind elem with
   | Scalar d ->
     let native_type =
       match (M.result d).native with
       | Float64 -> "double"
       | _ -> "int"
     in
     p "\t%s *output = %s(result);\n" native_type storage;
     if d = F64 && not accessor
     then
       p
         "\tif (xp_r_copy_dense_array(v, output, sizeof(*output))) {\n\
          \t\tUNPROTECT(1);\n\
          \t\treturn result;\n\
          \t}\n"
   | _ -> ());
  p "\tfor (size_t i = 0; i < count; ++i) {\n\t\t%s item;\n" ec;
  if accessor
  then p "\t\txp_r_accessor_get(v, i, &item, fn);\n"
  else p "\t\txp_r_array_get(v, i, &item, sizeof(item), fn);\n";
  (match R_kind.kind elem with
   | Scalar d ->
     let plan = M.result d in
     Option.iter
       (fun r ->
          p
            "\t\tif (!(%s)) xp_r_result_error(fn, \"contains an integer outside R's exact range\");\n"
            (collection_range r "item"))
       plan.check;
     (match plan.native with
      | Logical -> p "\t\toutput[i] = item != 0;\n"
      | Int32 -> p "\t\toutput[i] = (int)item;\n"
      | Float64 -> p "\t\toutput[i] = (double)item;\n")
   | String | Enum _ ->
     p "\t\tSEXP value = PROTECT(%s);\n" (ret_call elem "item" "fn");
     p "\t\tSET_STRING_ELT(result, i, STRING_ELT(value, 0));\n\t\tUNPROTECT(1);\n"
   | _ -> p "\t\tSET_VECTOR_ELT(result, i, %s);\n" (ret_call elem "item" "fn"));
  p "\t}\n";
  if matrix then p "\tresult = xp_r_rows_matrix(result);\n";
  p
    {|	UNPROTECT(1);
	return result;
}

|}
;;

let value_handle_helpers b ty cls =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let name = helper ty in
  p
    {|XP_R_UNUSED static xp_value_handle
xp_r_arg_%s(SEXP x, const char *fn, const char *arg)
{
	return (xp_value_handle){ xp_r_arg_handle(x, 0, fn, arg), 0, NULL };
}

XP_R_UNUSED static SEXP
xp_r_ret_%s(xp_value_handle v, const char *fn)
{
	(void)fn;
	return xp_r_retain_callback_handle(v, &%s, %s);
}

|}
    name
    name
    (Class.type_symbol cls)
    (finalizer cls)
;;

let handle_collection_helpers b ty cls =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let name = helper ty in
  p
    {|static xp_status
xp_r_size_%s(void *ctx, size_t *out, xp_error **err)
{
	return xp_r_collection_size(ctx, out, err);
}

static xp_status
xp_r_get_%s(void *ctx, size_t i, void *out, xp_error **err)
{
	return xp_r_collection_get(ctx, i, out, err, sizeof(xp_handle));
}

XP_R_UNUSED static xp_accessor
xp_r_arg_%s(SEXP x, const char *fn, const char *arg)
{
	R_xlen_t count = xp_r_collection_length(x, VECSXP, fn, arg);
	xp_handle *data = count == 0 ? NULL : (xp_handle *)R_alloc((size_t)count, sizeof(*data));
	for (R_xlen_t i = 0; i < count; ++i) {
		data[i] = xp_r_arg_handle(VECTOR_ELT(x, i), 1, fn, arg);
	}
	return (xp_accessor){xp_r_collection_buffer(data, (size_t)count), xp_r_size_%s, xp_r_get_%s, NULL, NULL, {NULL, NULL}};
}

|}
    name
    name
    name
    name
    name;
  p
    {|XP_R_UNUSED static SEXP
xp_r_ret_%s_with_parent(xp_accessor v, const char *fn, SEXP parent, int read_only)
{
	size_t count = xp_r_accessor_size(v, fn);
	SEXP result = PROTECT(Rf_allocVector(VECSXP, xp_r_result_length(count, fn)));
	for (size_t i = 0; i < count; ++i) {
		SEXP handle = PROTECT(xp_r_prepare_handle(&%s, parent, %s));
		if (read_only) xp_r_mark_read_only(handle);
		xp_handle item = { NULL, NULL };
		xp_r_accessor_get(v, i, &item, fn);
		if (item.ptr != NULL) {
			R_SetExternalPtrAddr(handle, item.ptr);
			SET_VECTOR_ELT(result, i, handle);
		}
		UNPROTECT(1);
	}
	UNPROTECT(1);
	return result;
}

XP_R_UNUSED static SEXP
xp_r_ret_%s(xp_accessor v, const char *fn)
{
	return xp_r_ret_%s_with_parent(v, fn, R_NilValue, 0);
}

|}
    name
    (Class.type_symbol cls)
    (finalizer cls)
    name
    name
;;

let callback_trampoline ty = "xp_r_trampoline_" ^ helper ty
let callback_invoke ty = "xp_r_invoke_" ^ helper ty
let callback_tag ty = [%string "Rf_install(%{c_string (callback_invoke ty)})"]

let callback_helpers b ty ret args =
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let name = helper ty in
  let trampoline = callback_trampoline ty in
  let unit = R_kind.kind ret = Unit in
  let borrowed_result = Type.c_name ret = "xp_callback_borrowed" in
  let updates =
    List.mapi (fun i t -> i, R_kind.callback_inout t) args
    |> List.filter_map (fun (i, t) -> Option.map (fun t -> i, t) t)
  in
  let update_name i = "arg" ^ string_of_int (i + 1) in
  let output_names =
    (if unit then [] else [ "result" ]) @ List.map (fun (i, _) -> update_name i) updates
  in
  p "static SEXP\nxp_r_callback_body_%s(void *data)\n{\n" name;
  p "\txp_r_callback_call *c = (xp_r_callback_call *)data;\n";
  p "\tSEXP args = PROTECT(Rf_allocList(%d));\n" (List.length args);
  if args <> [] then p "\tSEXP node = args;\n";
  List.iteri
    (fun i t ->
       let value = Printf.sprintf "*(const %s *)c->args[%d]" (Type.c_name t) i in
       let value =
         match R_kind.kind t with
         | Handle cls ->
           Printf.sprintf
             "xp_r_retain_callback_handle(%s, &%s, %s)"
             value
             (Class.type_symbol cls)
             (finalizer cls)
         | _ ->
           (match R_kind.callback_inout t with
            | None -> ret_call t value (c_string "callback")
            | Some child ->
              let descriptor = Printf.sprintf "inout%d" i in
              p
                "\tconst xp_callback_inout *%s = (const xp_callback_inout *)c->args[%d];\n"
                descriptor
                i;
              p
                "\tif (!%s->value || !%s->write) xp_r_argument_error(\"callback\", %s, \"invalid \
                 writable reference\");\n"
                descriptor
                descriptor
                (c_string (update_name i));
              ret_call
                child
                (Printf.sprintf "*(const %s *)%s->value" (Type.c_name child) descriptor)
                (c_string "callback"))
       in
       p "\tSETCAR(node, %s);\n" value;
       if i + 1 < List.length args then p "\tnode = CDR(node);\n")
    args;
  p "\tSEXP call = PROTECT(Rf_lcons(c->state->function, args));\n";
  p "\tSEXP result = PROTECT(Rf_eval(call, R_GlobalEnv));\n";
  if updates <> []
  then p "\txp_r_check_list(result, %d, \"callback\", \"result\");\n" (List.length output_names);
  List.iter
    (fun (i, child) ->
       let label = c_string (update_name i) in
       let field = Printf.sprintf "xp_r_field(result, %s, \"callback\", \"result\")" label in
       p
         "\t%s updated%d = %s;\n"
         (Type.c_name child)
         i
         (arg_call child field (c_string "callback") label))
    updates;
  if unit
  then p "\t(void)result;\n"
  else (
    let value =
      if updates = [] then "result" else {|xp_r_field(result, "result", "callback", "result")|}
    in
    let converted =
      match R_kind.kind ret with
      | Handle _ when borrowed_result ->
        Printf.sprintf {|{ { xp_r_arg_handle(%s, 1, "callback", "result"), 0, NULL }, 0 }|} value
      | Handle _ ->
        Printf.sprintf {|{ xp_r_arg_handle(%s, 1, "callback", "result"), 0, NULL }|} value
      | _ -> arg_call ret value (c_string "callback") (c_string "result")
    in
    p "\t%s value = %s;\n" (Type.c_name ret) converted;
    p "\tc->status = c->sink(c->context, &value, c->error);\n");
  List.iter
    (fun (i, _) ->
       p
         "\tif (c->status == XP_OK) c->status = inout%d->write(inout%d->context, &updated%d, \
          c->error);\n"
         i
         i
         i)
    updates;
  p "\tUNPROTECT(3);\n\treturn R_NilValue;\n}\n\n";
  p
    "XP_R_UNUSED static xp_status\n\
     %s(void *data, const void *const *args, xp_callback_sink sink, void *context, xp_error **error)\n\
     {\n"
    trampoline;
  if not unit then p "\tif (sink == NULL) return XP_ERR_INVALID_ARGUMENT;\n";
  p
    "\treturn xp_r_call_callback(data, args, sink, context, error, xp_r_callback_body_%s);\n}\n\n"
    name;
  if not unit
  then (
    p "static SEXP\nxp_r_receive_body_%s(void *data)\n{\n" name;
    p "\txp_r_callback_call *c = (xp_r_callback_call *)data;\n";
    let value = Printf.sprintf "*(const %s *)c->value" (Type.c_name ret) in
    (match R_kind.kind ret with
     | Handle cls when borrowed_result ->
       p "\txp_r_borrowed_result *result = (xp_r_borrowed_result *)c->context;\n";
       p "\tconst xp_callback_borrowed value = %s;\n" value;
       p
         "\tif (value.parent >= result->nparents) xp_r_result_error(\"callback\", \"has an invalid \
          result parent\");\n";
       p
         "\tSET_VECTOR_ELT(result->holder, 0, \
          xp_r_retain_callback_handle_with_parent(value.handle, &%s, %s, \
          result->parents[value.parent]));\n"
         (Class.type_symbol cls)
         (finalizer cls)
     | Handle cls ->
       p
         "\tSET_VECTOR_ELT((SEXP)c->context, 0, xp_r_retain_callback_handle(%s, &%s, %s));\n"
         value
         (Class.type_symbol cls)
         (finalizer cls)
     | _ ->
       p "\tSET_VECTOR_ELT((SEXP)c->context, 0, %s);\n" (ret_call ret value (c_string "callback")));
    p "\treturn R_NilValue;\n}\n\n";
    p
      "static xp_status\nxp_r_receive_%s(void *context, const void *value, xp_error **error)\n{\n"
      name;
    p
      "\treturn xp_r_receive_callback_result(context, value, error, xp_r_receive_body_%s);\n}\n\n"
      name);
  List.iteri
    (fun position (i, child) ->
       let write = Printf.sprintf "%s_write_%d" name i in
       let value = Printf.sprintf "*(const %s *)c->value" (Type.c_name child) in
       p
         "static SEXP\n\
          %s_body(void *data)\n\
          {\n\
          \txp_r_callback_call *c = (xp_r_callback_call *)data;\n"
         write;
       p
         "\tSET_VECTOR_ELT((SEXP)c->context, %d, %s);\n\treturn R_NilValue;\n}\n\n"
         ((if unit then 0 else 1) + position)
         (ret_call child value (c_string "callback"));
       p "static xp_status\n%s(void *context, const void *value, xp_error **error)\n{\n" write;
       p "\treturn xp_r_receive_callback_result(context, value, error, %s_body);\n}\n\n" write)
    updates;
  let args_count = List.length args in
  let invoke = callback_invoke ty in
  let formals = List.init args_count (Printf.sprintf "SEXP arg%d") in
  p "static SEXP\n%s(%s)\n{\n" invoke (String.concat ", " ("SEXP handle" :: formals));
  p "\txp_callback *callback = xp_r_callback_result(handle, %s);\n" (callback_tag ty);
  if updates <> []
  then (
    p
      "\tstatic const char *const names[] = { %s };\n"
      (String.concat ", " (List.map c_string output_names));
    p "\tSEXP holder = PROTECT(xp_r_alloc_list(%d, names));\n" (List.length output_names));
  List.iteri
    (fun i t ->
       let actual = Printf.sprintf "arg%d" i in
       let label = c_string (Printf.sprintf "arg%d" (i + 1)) in
       let converted =
         match R_kind.kind t with
         | Handle _ ->
           Printf.sprintf "{ xp_r_arg_handle(%s, 1, \"callback\", %s), 0, NULL }" actual label
         | _ ->
           (match R_kind.callback_inout t with
            | None -> arg_call t actual (c_string "callback") label
            | Some child ->
              p
                "\t%s initial%d = %s;\n"
                (Type.c_name child)
                i
                (arg_call child actual (c_string "callback") label);
              Printf.sprintf "{ &initial%d, holder, %s_write_%d }" i name i)
       in
       p "\t%s value%d = %s;\n" (Type.c_name t) i converted)
    args;
  if args_count > 0
  then
    p
      "\tconst void *args[] = { %s };\n"
      (String.concat ", " (List.init args_count (Printf.sprintf "&value%d")));
  if (not unit) && updates = [] then p "\tSEXP holder = PROTECT(Rf_allocVector(VECSXP, 1));\n";
  if borrowed_result
  then (
    p
      "\tSEXP parents[] = { %s };\n"
      (String.concat ", " (List.init args_count (Printf.sprintf "arg%d")));
    p "\txp_r_borrowed_result result_context = { holder, parents, %d };\n" args_count);
  p "\txp_error *error = NULL;\n";
  p
    "\txp_status status = callback->fn(callback->userdata, %s, %s, %s, &error);\n"
    (if args_count = 0 then "NULL" else "args")
    (if unit then "NULL" else "xp_r_receive_" ^ name)
    (if unit then "NULL" else if borrowed_result then "&result_context" else "holder");
  p
    "\txp_r_drain_callbacks();\n\
     \tif (status != XP_OK) {\n\
     \t\txp_r_raise_shim_error(status, error);\n\
     \t}\n";
  if updates <> []
  then p "\tUNPROTECT(1);\n\treturn holder;\n}\n\n"
  else if unit
  then p "\treturn R_NilValue;\n}\n\n"
  else p "\tSEXP result = VECTOR_ELT(holder, 0);\n\tUNPROTECT(1);\n\treturn result;\n}\n\n"
;;

let emit b ~s3_class types =
  (* A buffer pointer and a vector of the same element read the same in R, so they share their helpers. *)
  let emitted = Hashtbl.create 16 in
  let first ty =
    let name = helper ty in
    if Hashtbl.mem emitted name
    then false
    else (
      Hashtbl.add emitted name ();
      true)
  in
  List.iter
    (fun ty ->
       if type_problem ty = None && R_kind.callback_inout ty = None
       then (
         match R_kind.kind ty with
         | Scalar d ->
           scalar_arg b d;
           scalar_ret b d
         | Enum e -> enum_helpers b e
         | Struct s -> struct_helpers b ~s3_class:(s3_class s) ty s
         | Tuple ts -> tuple_helpers b ty ts
         | Optional t -> optional_helpers b ty t
         | Variant ts ->
           if variant_problem ts = None
           then variant_helpers b ty ts
           else tagged_variant_helpers b ty ts
         | Array (t, extent) -> if first ty then collection_helpers b ty t extent ~accessor:false
         | Accessor t ->
           (match R_kind.handle_collection ty with
            | Some cls -> handle_collection_helpers b ty cls
            | None -> collection_helpers b ty t None ~accessor:true)
         | Callback (ret, args) -> callback_helpers b ty ret args
         | Handle cls when Type.c_name ty = "xp_value_handle" -> value_handle_helpers b ty cls
         | Unit | String | Handle _ -> ()
         | Pointer _ -> () (* R_kind.kind never yields a pointer *)))
    types
;;
