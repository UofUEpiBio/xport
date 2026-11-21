module S = Gdecl_schema

let keywords =
  [ "alignas"
  ; "alignof"
  ; "and"
  ; "auto"
  ; "bool"
  ; "break"
  ; "case"
  ; "catch"
  ; "char"
  ; "class"
  ; "const"
  ; "constexpr"
  ; "continue"
  ; "default"
  ; "delete"
  ; "do"
  ; "double"
  ; "else"
  ; "enum"
  ; "explicit"
  ; "export"
  ; "extern"
  ; "false"
  ; "float"
  ; "for"
  ; "friend"
  ; "goto"
  ; "if"
  ; "inline"
  ; "int"
  ; "long"
  ; "mutable"
  ; "namespace"
  ; "new"
  ; "not"
  ; "operator"
  ; "or"
  ; "private"
  ; "protected"
  ; "public"
  ; "register"
  ; "return"
  ; "short"
  ; "signed"
  ; "sizeof"
  ; "static"
  ; "struct"
  ; "switch"
  ; "template"
  ; "this"
  ; "throw"
  ; "true"
  ; "try"
  ; "typedef"
  ; "typename"
  ; "union"
  ; "unsigned"
  ; "using"
  ; "virtual"
  ; "void"
  ; "volatile"
  ; "while"
  ; "xor"
  ; "v"
  ]
;;

let esc s = if List.mem s keywords then s ^ "_" else s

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

let join = String.concat
let namespace = ref ""

let rec cxx_ty ?(boxed = fun _ -> false) t =
  let go = cxx_ty ~boxed in
  match t with
  | S.TInt -> "int64_t"
  | TFloat -> "double"
  | TBool -> "bool"
  | TString -> "std::string"
  | TBytes -> "gdecl::Bytes"
  | TList t ->
    "std::vector<"
    ^ cxx_ty t
    ^ ">" (* a vector of an incomplete type is fine, so no boxing below it *)
  | TOption t -> "std::optional<" ^ go t ^ ">"
  | TTuple ts -> "std::tuple<" ^ join ", " (List.map go ts) ^ ">"
  | TRef n -> "gdecl::Ref<" ^ !namespace ^ "::" ^ n ^ ">"
  | TData (n, a) ->
    let qualified = !namespace ^ "::" ^ n in
    let base = if a = [] then qualified else qualified ^ "<" ^ join ", " (List.map go a) ^ ">" in
    if boxed n then "gdecl::Box<" ^ base ^ ">" else base
  | TVar v -> v
;;

let rec by_value = function
  | S.TOption t -> by_value t
  | TTuple ts -> List.concat_map by_value ts
  | TData (n, a) -> n :: List.concat_map by_value a
  | _ -> []
;;

let payload_fields = function
  | S.Named fs -> fs
  | Pos ts -> List.mapi (fun i t -> Printf.sprintf "_%d" i, t) ts
;;

let is_enum (d : S.data) =
  d.d_params = []
  &&
  match d.d_body with
  | S.Sum (_ :: _ as vs) -> List.for_all (fun (v : S.variant) -> v.v_payload = S.Pos []) vs
  | _ -> false
;;

let ordering (s : S.t) =
  let fields_of (d : S.data) =
    match d.d_body with
    | S.Record fs -> List.map snd fs
    | Sum vs ->
      List.concat_map
        (fun (v : S.variant) ->
           match v.v_payload with
           | Pos ts -> ts
           | Named fs -> List.map snd fs)
        vs
  in
  let rec mentioned = function
    | S.TList t | TOption t -> mentioned t
    | TTuple ts -> List.concat_map mentioned ts
    | TData (n, args) -> n :: List.concat_map mentioned args
    | _ -> []
  in
  let rec under_list = function
    | S.TList t -> mentioned t
    | TOption t -> under_list t
    | TTuple ts -> List.concat_map under_list ts
    | TData (_, args) -> List.concat_map under_list args
    | _ -> []
  in
  let edges d = List.concat_map mentioned (fields_of d) in
  let reaches a b =
    let seen = Hashtbl.create 8 in
    let rec go n =
      match S.find_data s n with
      | None -> false
      | Some d ->
        List.exists
          (fun m ->
             m = b
             || ((not (Hashtbl.mem seen m))
                 &&
                 (Hashtbl.add seen m ();
                  go m)))
          (edges d)
    in
    go a
  in
  let in_cycle n m = reaches n m && reaches m n in
  let recursive n = reaches n n in
  let via_list n =
    List.exists
      (fun (u : S.data) ->
         in_cycle n u.d_name
         && List.exists (fun v -> in_cycle n v) (List.concat_map under_list (fields_of u)))
      s.datas
  in
  let partial_memo = Hashtbl.create 8
  and orderable_memo = Hashtbl.create 8 in
  let memo tbl d compute =
    match Hashtbl.find_opt tbl d.S.d_name with
    | Some b -> b
    | None ->
      Hashtbl.add tbl d.d_name false (* in progress: a cycle adds nothing new *);
      let b = compute () in
      Hashtbl.replace tbl d.d_name b;
      b
  in
  let rec ty_partial = function
    | S.TFloat -> true
    | TList t | TOption t -> ty_partial t
    | TTuple ts -> List.exists ty_partial ts
    | TData (n, args) ->
      (match S.find_data s n with
       | Some d -> d.d_params <> [] || recursive n || data_partial d || List.exists ty_partial args
       | None -> false)
    | _ -> false
  and data_partial d = memo partial_memo d (fun () -> List.exists ty_partial (fields_of d)) in
  let rec ty_orderable = function
    | S.TList t | TOption t -> ty_orderable t
    | TTuple ts -> List.for_all ty_orderable ts
    | TData (n, args) ->
      (match S.find_data s n with
       | Some d -> data_orderable d && List.for_all ty_orderable args
       | None -> true)
    | _ -> true
  and data_orderable d =
    match Hashtbl.find_opt orderable_memo d.S.d_name with
    | Some b -> b
    | None ->
      Hashtbl.add orderable_memo d.d_name true;
      let b = (not (via_list d.d_name)) && List.for_all ty_orderable (fields_of d) in
      Hashtbl.replace orderable_memo d.d_name b;
      b
  in
  fun ~parametric fields ->
    if List.for_all ty_orderable fields
    then
      Some
        (if parametric || List.exists ty_partial fields
         then "std::partial_ordering"
         else "std::strong_ordering")
    else None
;;

let reserved = [ "Builder" ]

let generate ~source (s : S.t) : string =
  let check_name name pos =
    if List.mem name reserved
    then
      raise (S.Gen_error (pos, Printf.sprintf "the name %s is reserved by the C++ generator" name))
  in
  List.iter (fun (d : S.data) -> check_name d.d_name d.d_pos) s.datas;
  List.iter (fun (n : S.node) -> check_name n.n_name n.n_pos) s.nodes;
  let b = Buffer.create 8192 in
  let p fmt = Printf.ksprintf (Buffer.add_string b) fmt in
  let ns = esc (snake s.name) in
  namespace := ns;
  let guard =
    Printf.sprintf
      "GDECL_%s_%s_HPP"
      (String.uppercase_ascii (snake s.name))
      (String.uppercase_ascii
         (String.sub (Digest.to_hex (Digest.string (Marshal.to_string s []))) 0 8))
  in
  let tmpl ps =
    match ps with
    | [] -> ""
    | ps -> "template <" ^ join ", " (List.map (fun x -> "class " ^ x) ps) ^ ">\n"
  in
  let targs ps =
    match ps with
    | [] -> ""
    | ps -> "<" ^ join ", " ps ^ ">"
  in
  Buffer.add_string
    b
    {%string|// Generated by gdecl from %{source}. Do not edit.
#ifndef %{guard}
#define %{guard}

#include "gdecl_rt.hpp"

namespace %{ns} {

using gdecl::to_value;
using gdecl::from_value;

|};
  (* forward declarations, so nodes and data can mention each other *)
  List.iter
    (fun (d : S.data) ->
       if is_enum d
       then p "enum class %s : int64_t;\n" d.d_name
       else p "%sstruct %s;\n" (tmpl d.d_params) d.d_name)
    s.datas;
  List.iter (fun (n : S.node) -> p "struct %s;\n" n.n_name) s.nodes;
  p "\n";
  (* d -> m when d holds m by value; m shares a cycle with d when each reaches the other *)
  let data_fields (d : S.data) =
    match d.d_body with
    | S.Record fs -> fs
    | Sum vs -> List.concat_map (fun (v : S.variant) -> payload_fields v.v_payload) vs
  in
  let edges d = List.concat_map (fun (_, t) -> by_value t) (data_fields d) in
  let reaches a b =
    let seen = Hashtbl.create 8 in
    let rec go n =
      List.exists
        (fun m ->
           m = b
           || ((not (Hashtbl.mem seen m))
               &&
               (Hashtbl.add seen m ();
                match S.find_data s m with
                | Some d' -> go' d'
                | None -> false)))
        (match S.find_data s n with
         | Some d -> edges d
         | None -> [])
    and go' (d : S.data) = go d.d_name in
    go a
  in
  let in_cycle_with d m = reaches d m && reaches m d in
  let order = ordering s in
  let cxx_ty_in (d : S.data) t = cxx_ty ~boxed:(in_cycle_with d.d_name) t in
  let emitted = Hashtbl.create 8 in
  let rec emit_data (d : S.data) =
    if not (Hashtbl.mem emitted d.d_name)
    then (
      Hashtbl.add emitted d.d_name ();
      let deps =
        match d.d_body with
        | S.Record fs -> List.concat_map (fun (_, t) -> by_value t) fs
        | Sum vs ->
          List.concat_map
            (fun (v : S.variant) ->
               List.concat_map (fun (_, t) -> by_value t) (payload_fields v.v_payload))
            vs
      in
      List.iter
        (fun n ->
           match S.find_data s n with
           | Some d' when not (in_cycle_with d.d_name n) -> emit_data d'
           | _ -> ())
        deps;
      let field (f, t) = Printf.sprintf "\t%s %s;\n" (cxx_ty_in d t) (esc f) in
      if is_enum d
      then (
        p "enum class %s : int64_t {\n" d.d_name;
        (match d.d_body with
         | S.Sum vs -> List.iter (fun (v : S.variant) -> p "\t%s,\n" v.v_name) vs
         | _ -> ());
        p "};\n\n")
      else (
        let parametric = d.d_params <> [] in
        let cmp name fields =
          match order ~parametric (List.map snd fields) with
          | Some category -> p "\t%s operator<=>(const %s &) const = default;\n" category name
          | None -> p "\tbool operator==(const %s &) const = default;\n" name
        in
        p "%sstruct %s {\n" (tmpl d.d_params) d.d_name;
        (match d.d_body with
         | S.Record fs ->
           List.iter (fun f -> p "%s" (field f)) fs;
           cmp d.d_name fs
         | Sum vs ->
           List.iter
             (fun (v : S.variant) ->
                p "\tstruct %s {\n" v.v_name;
                List.iter (fun f -> p "\t%s" (field f)) (payload_fields v.v_payload);
                p "\t";
                cmp v.v_name (payload_fields v.v_payload);
                p "\t};\n")
             vs;
           p "\tstd::variant<%s> v;\n" (join ", " (List.map (fun (v : S.variant) -> v.v_name) vs));
           cmp d.d_name (data_fields d));
        p "};\n\n"))
  in
  List.iter emit_data s.datas;
  List.iter
    (fun (n : S.node) ->
       p "struct %s {\n" n.n_name;
       List.iter (fun (f, t) -> p "\t%s %s;\n" (cxx_ty t) (esc f)) n.n_fields;
       (match order ~parametric:false (List.map snd n.n_fields) with
        | Some category -> p "\t%s operator<=>(const %s &) const = default;\n" category n.n_name
        | None -> p "\tbool operator==(const %s &) const = default;\n" n.n_name);
       p "};\n\n")
    s.nodes;
  let arr items =
    if items = []
    then "gdecl::Value {gdecl::Array {}}"
    else "gdecl::Value {gdecl::Array {" ^ join ", " items ^ "}}"
  in
  let tag i = Printf.sprintf "gdecl::Value {int64_t(%d)}" i in
  let enc x t =
    ignore t;
    Printf.sprintf "to_value(c, %s)" x
  in
  List.iter
    (fun (d : S.data) ->
       if is_enum d
       then p "gdecl::Value to_value(const gdecl::Canon &c, %s r);\n" d.d_name
       else
         Buffer.add_string
           b
           [%string
             "%{tmpl d.d_params}gdecl::Value to_value(const gdecl::Canon &c, const \
              %{d.d_name}%{targs d.d_params} &r);\n"])
    s.datas;
  List.iter
    (fun (n : S.node) -> p "gdecl::Value to_value(const gdecl::Canon &c, const %s &r);\n" n.n_name)
    s.nodes;
  p "\n";
  List.iter
    (fun (d : S.data) ->
       if is_enum d
       then
         p
           "inline gdecl::Value to_value(const gdecl::Canon &, %s r) {\n\treturn %s;\n}\n\n"
           d.d_name
           (arr [ "gdecl::Value {int64_t(r)}" ])
       else (
         Buffer.add_string
           b
           {%string|%{tmpl d.d_params}inline gdecl::Value to_value(const gdecl::Canon &c, const %{d.d_name}%{targs d.d_params} &r) {
|};
         (match d.d_body with
          | S.Record fs ->
            p "\treturn %s;\n" (arr (List.map (fun (f, t) -> enc ("r." ^ esc f) t) fs))
          | Sum vs ->
            p "\tswitch (r.v.index()) {\n";
            List.iteri
              (fun i (v : S.variant) ->
                 p
                   "\tcase %d: {\n\
                    \t\t[[maybe_unused]] const auto &x = std::get<%d>(r.v);\n\
                    \t\treturn %s;\n\
                    \t}\n"
                   i
                   i
                   (arr
                      (tag i
                       :: List.map (fun (f, t) -> enc ("x." ^ esc f) t) (payload_fields v.v_payload)
                      )))
              vs;
            p "\t}\n\tstd::unreachable();\n");
         p "}\n\n"))
    s.datas;
  List.iteri
    (fun i (n : S.node) ->
       p
         "inline gdecl::Value to_value(const gdecl::Canon &c, const %s &r) {\n\
          \t[[maybe_unused]] auto &&_ = c;\n\
          \treturn %s;\n\
          }\n\n"
         n.n_name
         (arr (tag i :: List.map (fun (f, t) -> enc ("r." ^ esc f) t) n.n_fields)))
    s.nodes;
  (* every field of every concrete struct must be encodable; checked here, after all overloads are declared *)
  let assert_field owner (f, t) =
    ignore t;
    Buffer.add_string
      b
      [%string
        "static_assert(gdecl::is_serializable<decltype(%{owner}::%{esc f})>::value, \
         \"%{owner}.%{f}: no to_value for this type\");\n"]
  in
  List.iter
    (fun (d : S.data) ->
       if d.d_params = [] && not (is_enum d)
       then (
         match d.d_body with
         | S.Record fs -> List.iter (assert_field d.d_name) fs
         | Sum vs ->
           List.iter
             (fun (v : S.variant) ->
                List.iter (assert_field (d.d_name ^ "::" ^ v.v_name)) (payload_fields v.v_payload))
             vs))
    s.datas;
  List.iter (fun (n : S.node) -> List.iter (assert_field n.n_name) n.n_fields) s.nodes;
  p "\n";
  let dec_sig name =
    Printf.sprintf "gdecl::Decoder &d, const gdecl::Value &v, gdecl::As<%s>" name
  in
  List.iter
    (fun (d : S.data) ->
       Buffer.add_string
         b
         [%string
           "%{tmpl d.d_params}[[nodiscard]] std::optional<%{d.d_name}%{targs d.d_params}> \
            from_value(%{dec_sig (d.d_name ^ targs d.d_params)});\n"])
    s.datas;
  List.iter
    (fun (n : S.node) ->
       p "[[nodiscard]] std::optional<%s> from_value(%s);\n" n.n_name (dec_sig n.n_name))
    s.nodes;
  List.iteri
    (fun i (n : S.node) ->
       p "[[nodiscard]] constexpr int64_t node_tag(gdecl::As<%s>) { return %d; }\n" n.n_name i)
    s.nodes;
  p "\n";
  let read_fields ~ty ~src ~scope fields =
    List.iteri
      (fun i (f, t) ->
         Buffer.add_string
           b
           {%string|	auto f%{i#Int} = [&] {
		auto here = %{scope f i};
		return from_value(d, %{src i}, gdecl::As<%{ty t}> {});
	}();
	if (!f%{i#Int}) {
		return std::nullopt;
	}
|})
      fields
  in
  let moved fields = join ", " (List.mapi (fun i _ -> Printf.sprintf "std::move(*f%d)" i) fields) in
  let field_scope f _ = Printf.sprintf "d.field(\"%s\")" f in
  List.iter
    (fun (d : S.data) ->
       let self = d.d_name ^ targs d.d_params in
       if is_enum d
       then (
         let names =
           match d.d_body with
           | S.Sum vs -> List.map (fun (v : S.variant) -> v.v_name) vs
           | _ -> []
         in
         let name_literals = join ", " (List.map (Printf.sprintf "\"%s\"") names) in
         Buffer.add_string
           b
           {%string|inline std::optional<%{d.d_name}> from_value(%{dec_sig d.d_name}) {
	static constexpr std::array<std::string_view, %{(List.length names)#Int}> names {%{name_literals}};
	const auto parts = d.variant("%{d.d_name}", names.size(), v);
	if (!parts || !d.arity(names[parts->tag], 0, *parts)) {
		return std::nullopt;
	}
	return static_cast<%{d.d_name}>(parts->tag);
}

|})
       else (
         Buffer.add_string
           b
           {%string|%{tmpl d.d_params}inline std::optional<%{self}> from_value(%{dec_sig self}) {
|};
         (match d.d_body with
          | S.Record fs ->
            let n = List.length fs in
            Buffer.add_string
              b
              {%string|	const auto items = d.items("record of %{n#Int} fields", %{n#Int}, v);
	if (!items) {
		return std::nullopt;
	}
|};
            read_fields
              ~ty:(cxx_ty_in d)
              ~src:(fun i -> Printf.sprintf "(*items)[%d]" i)
              ~scope:field_scope
              fs;
            p "\treturn %s {%s};\n" self (moved fs)
          | Sum vs ->
            Buffer.add_string
              b
              {%string|	const auto parts = d.variant("%{d.d_name}", %{(List.length vs)#Int}, v);
	if (!parts) {
		return std::nullopt;
	}
	switch (parts->tag) {
|};
            List.iteri
              (fun i (v : S.variant) ->
                 let fs = payload_fields v.v_payload in
                 Buffer.add_string
                   b
                   {%string|	case %{i#Int}: {
		auto ctor = d.field("%{v.v_name}");
|};
                 Buffer.add_string
                   b
                   {%string|		if (!d.arity("%{v.v_name}", %{(List.length fs)#Int}, *parts)) {
			return std::nullopt;
		}
|};
                 let scope =
                   match v.v_payload with
                   | S.Named _ -> field_scope
                   | Pos _ -> fun _ i -> Printf.sprintf "d.index(%d)" i
                 in
                 let sub = Buffer.create 256 in
                 let save = Buffer.contents b in
                 Buffer.clear b;
                 read_fields
                   ~ty:(cxx_ty_in d)
                   ~src:(fun i -> Printf.sprintf "parts->fields[%d]" i)
                   ~scope
                   fs;
                 Buffer.add_buffer sub b;
                 Buffer.clear b;
                 Buffer.add_string b save;
                 String.split_on_char '\n' (Buffer.contents sub)
                 |> List.iter (fun l -> if l <> "" then p "\t%s\n" l);
                 Buffer.add_string
                   b
                   {%string|		return %{self} {%{self}::%{v.v_name} {%{moved fs}}};
	}
|})
              vs;
            p "\t}\n\tstd::unreachable();\n");
         p "}\n\n"))
    s.datas;
  List.iter
    (fun (n : S.node) ->
       Buffer.add_string
         b
         {%string|inline std::optional<%{n.n_name}> from_value(%{dec_sig n.n_name}) {
|};
       p
         {|	const auto items = d.node_fields(%d, v);
	if (!items) {
		return std::nullopt;
	}
|}
         (List.length n.n_fields);
       read_fields
         ~ty:cxx_ty
         ~src:(fun i -> Printf.sprintf "(*items)[%d]" i)
         ~scope:field_scope
         n.n_fields;
       Buffer.add_string
         b
         {%string|	return %{n.n_name} {%{moved n.n_fields}};
}

|})
    s.nodes;
  let acyclic_checks prefix =
    List.iter
      (fun (nd : S.node) ->
         List.iter
           (fun f ->
              Buffer.add_string
                b
                {%string|		for (const auto &scc : gdecl::cycles(%{prefix}%{snake nd.n_name}_, [](const %{nd.n_name} &r) { return gdecl::ref_ids(r.%{esc f}); })) {
			for (uint32_t id : scc) {
				errs.push_back(gdecl::Problem {.kind = gdecl::Problem::Kind::Cycle, .node_type = "%{nd.n_name}", .id = id, .field = "%{f}", .cycle = scc});
			}
		}
|})
           nd.n_acyclic)
      s.nodes
  in
  p "class Builder : public gdecl::BuilderBase {\n";
  List.iter (fun (n : S.node) -> p "\tgdecl::Table<%s> %s_;\n" n.n_name (snake n.n_name)) s.nodes;
  p "\npublic:\n";
  List.iter
    (fun (n : S.node) ->
       let sn = snake n.n_name in
       Buffer.add_string
         b
         {%string|	[[nodiscard]] gdecl::Declared<%{n.n_name}> declare_%{sn}() {
		auto d = make<%{n.n_name}>(next_++);
		%{sn}_.declare(d.ref.id());
		return d;
	}
|};
       Buffer.add_string
         b
         [%string
           "\tvoid define_%{sn}(gdecl::Ticket<%{n.n_name}> &&ticket, %{n.n_name} body) { \
            %{sn}_.define(take(std::move(ticket)), std::move(body)); }\n\n"])
    s.nodes;
  p "\t[[nodiscard]] gdecl::Result<gdecl::Value> finish(gdecl::Ref<%s> root) const {\n" s.root;
  p "\t\tgdecl::Problems errs;\n";
  List.iter
    (fun (nd : S.node) -> p "\t\t%s_.note_undefined(\"%s\", errs);\n" (snake nd.n_name) nd.n_name)
    s.nodes;
  p
    {|		if (!errs.empty()) {
			return std::unexpected(std::move(errs));
		}
|};
  acyclic_checks "";
  p
    {|		if (!errs.empty()) {
			return std::unexpected(std::move(errs));
		}
|};
  p
    {|		gdecl::Canon c;
		c.owner = owner();
		c.index.assign(next_, -1);
		int64_t n = 0;
|};
  List.iter (fun (nd : S.node) -> p "\t\t%s_.number(c, n);\n" (snake nd.n_name)) s.nodes;
  p "\t\tgdecl::Array nodes;\n";
  List.iter (fun (nd : S.node) -> p "\t\t%s_.append_nodes(c, nodes);\n" (snake nd.n_name)) s.nodes;
  p
    {|		gdecl::Value doc {gdecl::Array {gdecl::Value {std::string(%S)}, to_value(c, root), gdecl::Value {std::move(nodes)}}};
		if (!c.problems.empty()) {
			return std::unexpected(std::move(c.problems));
		}
		return doc;
	}

|}
    s.name;
  p
    {|	[[nodiscard]] gdecl::Result<std::string> finish_cbor(gdecl::Ref<%s> root) const {
		return finish(root).and_then([](const gdecl::Value &doc) { return gdecl::to_cbor(doc); });
	}
};

|}
    s.root;
  let root_ty = s.root in
  p "class Graph : public gdecl::GraphBase {\n";
  List.iter (fun (n : S.node) -> p "\tgdecl::Table<%s> %s_;\n" n.n_name (snake n.n_name)) s.nodes;
  Buffer.add_string
    b
    {%string|	gdecl::Ref<%{root_ty}> root_;

	Graph(uint32_t owner, gdecl::Ref<%{root_ty}> root)
	    : GraphBase(owner)
	    , root_(root) {
	}

public:
|};
  let count = List.length s.nodes in
  p
    "\t[[nodiscard]] static gdecl::Read<Graph> of_value(const gdecl::Value &doc) {\n\
     \t\tstatic constexpr std::array<std::string_view, %d> names {%s};\n\
     \t\tauto header = gdecl::read_document(doc, %S, names);\n\
     \t\tif (!header) {\n\
     \t\t\treturn std::unexpected(std::move(header.error()));\n\
     \t\t}\n\
     \t\tgdecl::Decoder d(names, std::move(header->tags));\n\
     \t\tconst auto root = [&] {\n\
     \t\t\tauto here = d.at(\"root\");\n\
     \t\t\treturn from_value(d, *header->root, gdecl::As<gdecl::Ref<%s>> {});\n\
     \t\t}();\n\
     \t\tif (!root) {\n\
     \t\t\treturn std::unexpected(d.take_errors());\n\
     \t\t}\n\
     \t\tGraph g(d.owner(), *root);\n\
     \t\tfor (size_t i = 0; i < d.node_count(); i++) {\n\
     \t\t\tswitch (d.tag_of(i)) {\n"
    count
    (join ", " (List.map (fun (n : S.node) -> Printf.sprintf "\"%s\"" n.n_name) s.nodes))
    s.name
    root_ty;
  List.iteri
    (fun i (n : S.node) ->
       Buffer.add_string
         b
         {%string|			case %{i#Int}:
				g.%{snake n.n_name}_.declare(static_cast<uint32_t>(i));
				break;
|})
    s.nodes;
  p
    {|			}
		}
		for (size_t i = 0; i < d.node_count(); i++) {
			switch (d.tag_of(i)) {
|};
  List.iteri
    (fun i (n : S.node) ->
       p
         "\t\t\tcase %d: {\n\
          \t\t\t\tauto here = d.at(\"%s#\" + std::to_string(i));\n\
          \t\t\t\tif (auto body = from_value(d, header->nodes[i], gdecl::As<%s> {})) {\n\
          \t\t\t\t\tg.%s_.define(static_cast<uint32_t>(i), std::move(*body));\n\
          \t\t\t\t}\n\
          \t\t\t\tbreak;\n\
          \t\t\t}\n"
         i
         n.n_name
         n.n_name
         (snake n.n_name))
    s.nodes;
  p
    {|			}
		}
		gdecl::ReadErrors errors = d.take_errors();
		if (!errors.empty()) {
			return std::unexpected(std::move(errors));
		}
		gdecl::Problems errs;
|};
  acyclic_checks "g.";
  p
    "\t\tfor (const gdecl::Problem &e : errs) {\n\
     \t\t\terrors.push_back(gdecl::to_string(e));\n\
     \t\t}\n\
     \t\tif (!errors.empty()) {\n\
     \t\t\treturn std::unexpected(std::move(errors));\n\
     \t\t}\n\
     \t\treturn g;\n\
     \t}\n\n\
     \t[[nodiscard]] static gdecl::Read<Graph> of_cbor(std::string_view bytes) {\n\
     \t\tauto doc = gdecl::from_cbor(bytes);\n\
     \t\tif (!doc) {\n\
     \t\t\treturn std::unexpected(gdecl::ReadErrors {std::move(doc.error())});\n\
     \t\t}\n\
     \t\treturn of_value(*doc);\n\
     \t}\n\n\
     \t[[nodiscard]] gdecl::Ref<%s> root() const { return root_; }\n\n"
    root_ty;
  List.iter
    (fun (n : S.node) ->
       let sn = snake n.n_name in
       Buffer.add_string
         b
         {%string|	[[nodiscard]] const %{n.n_name} &operator[](gdecl::Ref<%{n.n_name}> r) const { return %{sn}_.get(checked(r.owner(), r.id())); }
	[[nodiscard]] std::vector<gdecl::Ref<%{n.n_name}>> all_%{sn}() const {
		std::vector<gdecl::Ref<%{n.n_name}>> out;
		for (uint32_t id : %{sn}_.ids) {
			out.push_back(make_ref<%{n.n_name}>(id));
		}
		return out;
	}
|})
    s.nodes;
  p "};\n\n";
  Buffer.add_string
    b
    {%string|} // namespace %{ns}

#endif /* !%{guard} */
|};
  Buffer.contents b
;;
