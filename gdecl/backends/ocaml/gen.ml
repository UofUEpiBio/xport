module S = Gdecl_schema

let keywords =
  [ "and"
  ; "as"
  ; "assert"
  ; "begin"
  ; "class"
  ; "constraint"
  ; "do"
  ; "done"
  ; "downto"
  ; "else"
  ; "end"
  ; "exception"
  ; "external"
  ; "false"
  ; "for"
  ; "fun"
  ; "function"
  ; "functor"
  ; "if"
  ; "in"
  ; "include"
  ; "inherit"
  ; "initializer"
  ; "lazy"
  ; "let"
  ; "match"
  ; "method"
  ; "module"
  ; "mutable"
  ; "new"
  ; "nonrec"
  ; "object"
  ; "of"
  ; "open"
  ; "or"
  ; "private"
  ; "rec"
  ; "sig"
  ; "struct"
  ; "then"
  ; "to"
  ; "true"
  ; "try"
  ; "type"
  ; "val"
  ; "virtual"
  ; "when"
  ; "while"
  ; "with"
  ; "mod"
  ; "land"
  ; "lor"
  ; "lxor"
  ; "lsl"
  ; "lsr"
  ; "asr"
  ; "unit"
  ; "int"
  ; "float"
  ; "bool"
  ; "string"
  ; "list"
  ; "option"
  ; "array"
  ; "ref"
  ]
;;

let snake s =
  let b = Buffer.create 16 in
  String.iteri
    (fun i c ->
       if c >= 'A' && c <= 'Z'
       then (
         if i > 0 && s.[i - 1] <> '_' then Buffer.add_char b '_';
         Buffer.add_char b (Char.lowercase_ascii c))
       else Buffer.add_char b c)
    s;
  Buffer.contents b
;;

let esc s = if List.mem s keywords then s ^ "_" else s
let tname n = esc (snake n)
let bname n = snake n ^ "_body"
let fname f = esc f
let generated_modules = [ "Graph"; "Builder" ]

let check_names (s : S.t) =
  let fail pos fmt = Printf.ksprintf (fun m -> raise (S.Gen_error (pos, m))) fmt in
  let types = Hashtbl.create 16
  and modules = Hashtbl.create 16 in
  let claim tbl name what pos clash =
    match Hashtbl.find_opt tbl name with
    | Some other -> fail pos "%s clashes with %s in the generated OCaml (%s)" what other clash
    | None -> Hashtbl.add tbl name what
  in
  List.iter
    (fun (d : S.data) ->
       claim
         types
         (tname d.d_name)
         (Printf.sprintf "`%s`" d.d_name)
         d.d_pos
         (Printf.sprintf "both become the OCaml type `%s`" (tname d.d_name)))
    s.datas;
  List.iter
    (fun (n : S.node) ->
       let t = tname n.n_name in
       if t = "t"
       then
         fail
           n.n_pos
           "node %s becomes the OCaml type `t`, which clashes with Graph.t and Builder.t"
           n.n_name;
       if List.mem n.n_name generated_modules
       then
         fail
           n.n_pos
           "node %s becomes a module that clashes with the generated module %s"
           n.n_name
           n.n_name;
       claim
         types
         t
         (Printf.sprintf "`%s`" n.n_name)
         n.n_pos
         (Printf.sprintf "both become the OCaml type `%s`" t);
       claim
         types
         (bname n.n_name)
         (Printf.sprintf "`%s`" n.n_name)
         n.n_pos
         (Printf.sprintf "both become the OCaml type `%s`" (bname n.n_name));
       claim modules n.n_name (Printf.sprintf "`%s`" n.n_name) n.n_pos "duplicate module")
    s.nodes
;;

let join = String.concat

let rec ml_ty = function
  | S.TInt -> "int"
  | TFloat -> "float"
  | TBool -> "bool"
  | TString | TBytes -> "string"
  | TList t -> "(" ^ ml_ty t ^ ") list"
  | TOption t -> "(" ^ ml_ty t ^ ") option"
  | TTuple ts -> "(" ^ join " * " (List.map ml_ty ts) ^ ")"
  | TRef n -> tname n
  | TData (n, []) -> tname n
  | TData (n, args) -> "(" ^ join ", " (List.map ml_ty args) ^ ") " ^ tname n
  | TVar v -> "'" ^ v
;;

let tparams = function
  | [] -> ""
  | [ p ] -> "'" ^ p ^ " "
  | ps -> "(" ^ join ", " (List.map (fun p -> "'" ^ p) ps) ^ ") "
;;

let rec to_v = function
  | S.TInt -> "(fun i -> Gdecl_rt.Value.Int (Int64.of_int i))"
  | TFloat -> "(fun f -> Gdecl_rt.Value.Float f)"
  | TBool -> "(fun b -> Gdecl_rt.Value.Bool b)"
  | TString -> "(fun s -> Gdecl_rt.Value.Str s)"
  | TBytes -> "(fun s -> Gdecl_rt.Value.Bytes s)"
  | TList t -> Printf.sprintf "(fun l -> Gdecl_rt.Value.Arr (List.map %s l))" (to_v t)
  | TOption t ->
    Printf.sprintf
      "(function Option.None -> Gdecl_rt.Value.Null | Option.Some x -> Gdecl_rt.Value.Arr [ %s x ])"
      (to_v t)
  | TTuple ts ->
    let vars = List.mapi (fun i _ -> Printf.sprintf "x%d" i) ts in
    Printf.sprintf
      "(fun (%s) -> Gdecl_rt.Value.Arr [ %s ])"
      (join ", " vars)
      (join "; " (List.map2 (fun t x -> Printf.sprintf "%s %s" (to_v t) x) ts vars))
  | TRef _ -> "(fun h -> Gdecl_rt.Value.Int (Int64.of_int (ids (Gdecl_rt.Handle.id h))))"
  | TData (n, args) -> "(" ^ join " " ((tname n ^ "_to_value ids") :: List.map to_v args) ^ ")"
  | TVar v -> "cv_" ^ v
;;

(* Evaluation order matters for which error is reported first, and OCaml does not fix it for records and
   tuples, so decoding binds each part with a sequential let: [seq [(x, e); ...] result]. *)
let seq bindings result =
  "("
  ^ join "" (List.map (fun (x, e) -> Printf.sprintf "let %s = %s in " x e) bindings)
  ^ result
  ^ ")"
;;

let rec of_v tag_of = function
  | S.TInt -> "Gdecl_rt.Conv.int"
  | TFloat -> "Gdecl_rt.Conv.float"
  | TBool -> "Gdecl_rt.Conv.bool"
  | TString -> "Gdecl_rt.Conv.string"
  | TBytes -> "Gdecl_rt.Conv.bytes"
  | TList t -> Printf.sprintf "(Gdecl_rt.Conv.list %s)" (of_v tag_of t)
  | TOption t -> Printf.sprintf "(Gdecl_rt.Conv.option %s)" (of_v tag_of t)
  | TTuple ts ->
    let n = List.length ts in
    let vars = List.mapi (fun i _ -> Printf.sprintf "x%d" i) ts in
    Printf.sprintf
      "(fun path v -> match Gdecl_rt.Conv.items ~what:\"tuple of %d\" path %d v with [ %s ] -> %s \
       | _ -> assert false)"
      n
      n
      (join "; " vars)
      (seq
         (List.mapi
            (fun i t ->
               ( Printf.sprintf "d%d" i
               , [%string "%{of_v tag_of t} (Gdecl_rt.Path.index %{i#Int} path) x%{i#Int}"] ))
            ts)
         ("(" ^ join ", " (List.mapi (fun i _ -> Printf.sprintf "d%d" i) ts) ^ ")"))
  | TRef n ->
    Printf.sprintf
      "(fun path v -> tbl.t_%s.(tbl.idx.(Gdecl_rt.Conv.node_ref ~tags:tbl.tags ~names:node_names \
       ~expected:%d path v)))"
      (tname n)
      (tag_of n)
  | TData (n, args) ->
    "(" ^ join " " ((tname n ^ "_of_value tbl") :: List.map (of_v tag_of) args) ^ ")"
  | TVar v -> "cd_" ^ v
;;

let refs_of ty x =
  match ty with
  | S.TRef _ -> Printf.sprintf "[ %s ]" x
  | TOption _ -> Printf.sprintf "Option.to_list %s" x
  | _ -> x
;;

let generate ~source (s : S.t) : string =
  check_names s;
  let b = Buffer.create 8192 in
  let acc = Buffer.create 1024 in
  let pacc fmt = Printf.ksprintf (Buffer.add_string acc) fmt in
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let nodes = s.nodes in
  let tag_of n = Option.get (S.node_index s n) in
  let of_v = of_v tag_of in
  p "(* Generated by gdecl from %s. Do not edit. *)\n[@@@warning \"-a\"]\n\n" source;
  let first = ref true in
  let kw () =
    if !first
    then (
      first := false;
      "type")
    else "and"
  in
  let record_body fs =
    "{ " ^ join "; " (List.map (fun (f, t) -> fname f ^ " : " ^ ml_ty t) fs) ^ " }"
  in
  List.iter
    (fun (d : S.data) ->
       let head = [%string "%{kw ()} %{tparams d.d_params}%{tname d.d_name}"] in
       match d.d_body with
       | S.Record [] -> p "%s = Stdlib.Unit.t\n" head
       | Record fs -> p "%s = %s\n" head (record_body fs)
       | Sum vs ->
         p "%s =\n" head;
         List.iter
           (fun (v : S.variant) ->
              match v.v_payload with
              | Pos [] -> p "  | %s\n" v.v_name
              | Pos ts -> p "  | %s of %s\n" v.v_name (join " * " (List.map ml_ty ts))
              | Named fs -> p "  | %s of %s\n" v.v_name (record_body fs))
           vs)
    s.datas;
  List.iter
    (fun (n : S.node) ->
       Buffer.add_string
         b
         [%string "%{kw ()} %{tname n.n_name} = %{bname n.n_name} Gdecl_rt.Handle.t\n"];
       match n.n_fields with
       | [] -> p "and %s = Stdlib.Unit.t\n" (bname n.n_name)
       | fs -> p "and %s = %s\n" (bname n.n_name) (record_body fs))
    nodes;
  List.iter
    (fun (n : S.node) ->
       Buffer.add_string
         acc
         {%string|module %{n.n_name} = struct
  type t = %{tname n.n_name}
  type body = %{bname n.n_name}
  let node_id (h : t) = _handle_id h
  let force (h : t) : body = _handle_force h
  let equal (a : t) (b : t) = _handle_equal a b
  let hash (h : t) = _handle_hash h
|};
       List.iter
         (fun (f, _) -> pacc "  let %s (h : t) = (_handle_force h).%s\n" (fname f) (fname f))
         n.n_fields;
       pacc "end\n\n")
    nodes;
  p
    "let node_names = [| %s |]\n\n"
    (join "; " (List.map (fun (n : S.node) -> Printf.sprintf "%S" n.n_name) nodes));
  p
    {|type _tables =
  { tags : int Stdlib.Array.t
  ; idx : int Stdlib.Array.t
|};
  List.iter
    (fun (n : S.node) ->
       p "  ; mutable t_%s : %s Stdlib.Array.t\n" (tname n.n_name) (tname n.n_name))
    nodes;
  p "  }\n\n";
  let first = ref true in
  let fn () =
    if !first
    then (
      first := false;
      "let rec")
    else "and"
  in
  let poly params ret =
    if params = []
    then ""
    else Printf.sprintf " : %s. %s" (join " " (List.map (fun p -> "'" ^ p) params)) ret
  in
  let arrow_to ps =
    join "" (List.map (fun p -> Printf.sprintf "('%s -> Gdecl_rt.Value.t) -> " p) ps)
  in
  let arrow_of ps =
    join
      ""
      (List.map (fun p -> Printf.sprintf "(Gdecl_rt.Path.t -> Gdecl_rt.Value.t -> '%s) -> " p) ps)
  in
  let fields_vals fs =
    join "; " (List.map (fun (f, t) -> Printf.sprintf "%s r.%s" (to_v t) (fname f)) fs)
  in
  let vars_n n = List.init n (fun i -> Printf.sprintf "a%d" i) in
  let list_pat vars = Printf.sprintf "[ %s ]" (join "; " vars) in
  let build_record ?(ctor = "") fs vars path =
    seq
      (List.map2
         (fun (f, t) x ->
            "d_" ^ f, Printf.sprintf "%s (Gdecl_rt.Path.field %S %s) %s" (of_v t) f path x)
         fs
         vars)
      (ctor
       ^ " { "
       ^ join "; " (List.map (fun (f, _) -> Printf.sprintf "%s = d_%s" (fname f) f) fs)
       ^ " }")
  in
  List.iter
    (fun (d : S.data) ->
       let ty =
         match d.d_params with
         | [] -> tname d.d_name
         | ps -> "(" ^ join ", " (List.map (fun p -> "'" ^ p) ps) ^ ") " ^ tname d.d_name
       in
       let encode_type =
         poly
           d.d_params
           (Printf.sprintf "(int -> int) -> %s%s -> Gdecl_rt.Value.t" (arrow_to d.d_params) ty)
       in
       let encoders = join " " (List.map (fun p -> "cv_" ^ p) d.d_params) in
       Buffer.add_string
         b
         {%string|%{fn ()} %{tname d.d_name}_to_value%{encode_type} =
  fun ids %{encoders} ->
|};
       (match d.d_body with
        | S.Record [] -> p "    fun () -> Gdecl_rt.Value.Arr []\n"
        | Record fs ->
          (* annotated, so two records that share a field name do not confuse the field lookup *)
          let any =
            match d.d_params with
            | [] -> tname d.d_name
            | ps -> "(" ^ join ", " (List.map (fun _ -> "_") ps) ^ ") " ^ tname d.d_name
          in
          p "    fun (r : %s) -> Gdecl_rt.Value.Arr [ %s ]\n" any (fields_vals fs)
        | Sum vs ->
          p "    function\n";
          List.iteri
            (fun i (v : S.variant) ->
               let tag = Printf.sprintf "Gdecl_rt.Value.Int %dL" i in
               match v.v_payload with
               | Pos [] -> p "    | %s -> Gdecl_rt.Value.Arr [ %s ]\n" v.v_name tag
               | Pos ts ->
                 let vars = vars_n (List.length ts) in
                 let arguments = join ", " vars in
                 let values =
                   join "; " (List.map2 (fun t x -> Printf.sprintf "%s %s" (to_v t) x) ts vars)
                 in
                 Buffer.add_string
                   b
                   [%string
                     "    | %{v.v_name} (%{arguments}) -> Gdecl_rt.Value.Arr [ %{tag}; %{values} ]\n"]
               | Named fs ->
                 Buffer.add_string
                   b
                   [%string
                     "    | %{v.v_name} r -> Gdecl_rt.Value.Arr [ %{tag}; %{fields_vals fs} ]\n"])
            vs);
       let decode_type =
         poly
           d.d_params
           (Printf.sprintf
              "_tables -> %sGdecl_rt.Path.t -> Gdecl_rt.Value.t -> %s"
              (arrow_of d.d_params)
              ty)
       in
       let decoders = join " " (List.map (fun p -> "cd_" ^ p) d.d_params) in
       Buffer.add_string
         b
         {%string|and %{tname d.d_name}_of_value%{decode_type} =
  fun tbl %{decoders} path v ->
|};
       (match d.d_body with
        | S.Record [] ->
          p "    (match Gdecl_rt.Conv.items ~what:\"record of 0 fields\" path 0 v with _ -> ())\n"
        | Record fs ->
          let n = List.length fs in
          let vars = vars_n n in
          Buffer.add_string
            b
            {%string|    (match Gdecl_rt.Conv.items ~what:"record of %{n#Int} fields" path %{n#Int} v with
     | %{list_pat vars} -> %{build_record fs vars "path"}
     | _ -> assert false)
|}
        | Sum vs ->
          p
            "    (match Gdecl_rt.Conv.variant ~name:%S ~count:%d path v with\n"
            d.d_name
            (List.length vs);
          List.iteri
            (fun i (v : S.variant) ->
               let cpath = Printf.sprintf "(Gdecl_rt.Path.field %S path)" v.v_name in
               let n =
                 match v.v_payload with
                 | Pos ts -> List.length ts
                 | Named fs -> List.length fs
               in
               let vars = vars_n n in
               p
                 "     | (%d, rest) -> (match Gdecl_rt.Conv.arity ~ctor:%S ~expected:%d path rest \
                  with\n"
                 i
                 v.v_name
                 n;
               match v.v_payload with
               | Pos [] -> p "        | _ -> %s)\n" v.v_name
               | Pos ts ->
                 p
                   "        | %s -> %s\n        | _ -> assert false)\n"
                   (list_pat vars)
                   (seq
                      (List.mapi
                         (fun k (t, x) ->
                            ( Printf.sprintf "d%d" k
                            , [%string "%{of_v t} (Gdecl_rt.Path.index %{k#Int} %{cpath}) %{x}"] ))
                         (List.combine ts vars))
                      (Printf.sprintf
                         "%s (%s)"
                         v.v_name
                         (join ", " (List.mapi (fun k _ -> Printf.sprintf "d%d" k) ts))))
               | Named fs ->
                 p
                   "        | %s -> %s\n        | _ -> assert false)\n"
                   (list_pat vars)
                   (build_record ~ctor:v.v_name fs vars cpath))
            vs;
          p "     | _ -> assert false)\n");
       p "\n")
    s.datas;
  List.iteri
    (fun i (n : S.node) ->
       Buffer.add_string
         b
         {%string|%{fn ()} %{tname n.n_name}_to_value ids (r : %{bname n.n_name}) : Gdecl_rt.Value.t =
  Gdecl_rt.Value.Arr (Gdecl_rt.Value.Int %{i#Int}L :: [ %{fields_vals n.n_fields} ])
|};
       let nf = List.length n.n_fields in
       let vars = vars_n nf in
       let decoded = if nf = 0 then "()" else build_record n.n_fields vars "path" in
       Buffer.add_string
         b
         {%string|and %{tname n.n_name}_of_value tbl : Gdecl_rt.Path.t -> Gdecl_rt.Value.t -> %{bname n.n_name} = fun path v ->
  match Gdecl_rt.Conv.node ~fields:%{nf#Int} path v with
  | %{list_pat vars} -> %{decoded}
  | _ -> assert false
