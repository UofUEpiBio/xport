let ( let* ) = Result.bind

type rule = Gad.Config.Rule.body

type value =
  | Str of string
  | Flag of bool
  | List of string list
  | Rules of rule list
  | Instantiations of Gad.Config.Instantiation.body list

type source =
  | Default
  | Config of string
  | Cli

type kind =
  | String
  | Path
  | Exe
  | Bool
  | Enum of string list
  | Strings
  | Paths
  | Template_tables
  | Rule_tables

type key =
  { name : string
  ; kind : kind
  ; default : value option
  ; doc : string
  }

type config_source =
  { file : string
  ; text : string
  }

let registry =
  let key ?default name kind doc = { name; kind; default; doc } in
  [ key "rule" Rule_tables "declaration directives (TOML array of tables)"
  ; key
      "instantiate"
      Template_tables
      "class and function templates to instantiate (TOML array of tables)"
  ; key
      "library.name"
      String
      "names the export shim files and the consumer library; a letter, then letters, digits, _ or ."
  ; key
      "input.header"
      Path
      "the provider's header (single-header mode); one of header / compile_commands"
  ; key "input.compile_commands" Path "a compile_commands.json; one of header / compile_commands"
  ; key "input.flags" Strings ~default:(List []) "extra compiler flags"
  ; key
      "input.include_roots"
      Paths
      "declarations are taken from files under these (default: the header's directory; required \
       with compile_commands)"
  ; key
      "input.exclude_namespaces"
      Strings
      ~default:(List [ "detail"; "internal" ])
      "namespaces whose declarations are left out"
  ; key "frontend.name" (Enum [ "cxx" ]) ~default:(Str "cxx") "the provider-side frontend"
  ; key
      "frontend.exe"
      Exe
      ~default:(Str "xport-frontend-cxx")
      "the frontend executable (a path, or a name looked up on PATH)"
  ; key
      "frontend.cxx.exception_names"
      (Enum [ "hardcoded"; "prefer-hardcoded"; "prefer-rtti"; "rtti" ])
      ~default:(Str "prefer-hardcoded")
      "where the export shim takes a provider exception's type name from: hardcoded (the GAD's \
       names, no RTTI code), prefer-hardcoded (RTTI only when just std::exception matched), \
       prefer-rtti, rtti (an export shim compiled without RTTI is an error)"
  ; key "frontend.cxx.identity_types" Strings "qualified C++ records to expose as handles"
  ; key "frontend.cxx.value_types" Strings "qualified C++ aggregates to expose as values"
  ; key
      "frontend.cxx.value_projections"
      Strings
      "value conversions of the form CLASS=EXTRACT[,RECONSTRUCT]"
  ; key
      "frontend.cxx.pointer_facts"
      Strings
      "pointer contract facts a signature leaves open: DECLARATION#PARAMETER[#PATH]=FACTS"
  ; key "frontend.cxx.pointer_rules" Strings "pointer rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.ownership_facts"
      Strings
      "ownership facts a result leaves open: \
       DECLARATION#return=parent:self|static|unknown|param:NAME or ownership:owned"
  ; key "frontend.cxx.ownership_rules" Strings "ownership rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.direction_facts"
      Strings
      "direction facts a parameter leaves open: DECLARATION#PARAMETER=direction:in|out|inout"
  ; key "frontend.cxx.direction_rules" Strings "direction rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.exception_facts"
      Strings
      "exception facts for a function: DECLARATION#function=reporting:exceptions|status"
  ; key "frontend.cxx.exception_rules" Strings "exception rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.consume_facts"
      Strings
      "class argument facts: DECLARATION#PARAMETER=nullable:true|false (transfer and writable \
       restate the type)"
  ; key "frontend.cxx.consume_rules" Strings "consume rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.callback_facts"
      Strings
      "callback contracts the provider's signature leaves open: \
       DECLARATION#PARAMETER[#PATH]=invocation:calling_thread|any_thread"
  ; key
      "frontend.cxx.profile"
      (Enum [ "modern"; "none" ])
      ~default:(Str "modern")
      "the built-in contract rules of every client (a *_rules entry edits one by name: NAME: ... \
       replaces it, -NAME deletes it): modern, none (no built-in rules)"
  ; key
      "backend.name"
      (Enum (List.map (fun (f : Backend.t) -> f.name) Backend.all))
      "the output backend (required)"
  ; key
      "backend.r.value_classes"
      (Enum [ "list"; "s3" ])
      ~default:(Str "list")
      "R representation for value records"
  ; key
      "backend.r.custom_print"
      Strings
      "qualified value records whose S3 print method is supplied by the package"
  ; key
      "backend.julia.value_classes"
      (Enum [ "namedtuple"; "struct" ])
      ~default:(Str "namedtuple")
      "Julia representation for value records"
  ; key "output.export_dir" String ~default:(Str "export") "archive directory for the export shim"
  ; key
      "output.runtime_dir"
      String
      ~default:(Str "runtime")
      "archive directory for the runtime library; export/ and import/ hold each side's runtime"
  ; key
      "output.import_dir"
      String
      "archive directory for the import shim and binding (default: the backend's own)"
  ; key
      "output.allow_partial"
      Bool
      ~default:(Flag false)
      "warn about unsupported declarations and generate the remaining bindings"
  ; key "output.emit_gad" Bool ~default:(Flag false) "also put gad.cbor and gad.sexp in the archive"
  ; key
      "output.emit_config"
      Bool
      ~default:(Flag false)
      "also put the resolved settings in the archive as xport.toml"
  ]
;;

let find_key name = List.find_opt (fun k -> k.name = name) registry

module M = Map.Make (String)

type t = (value * source) M.t

let kind_text = function
  | String -> "string"
  | Path -> "path"
  | Exe -> "program"
  | Bool -> "true or false"
  | Enum l -> String.concat " | " l
  | Strings -> "list of strings"
  | Paths -> "list of paths"
  | Template_tables | Rule_tables -> "array of tables"
;;

let is_list = function
  | Strings | Paths -> true
  | _ -> false
;;

let absolute ~base p = if Filename.is_relative p then Filename.concat base p else p

let resolve_path kind ~base p =
  match kind with
  | Path | Paths -> absolute ~base p
  | Exe -> if String.contains p '/' then absolute ~base p else p
  | _ -> p
;;

let unknown_key_message name =
  let section =
    match String.rindex_opt name '.' with
    | Some i -> String.sub name 0 i
    | None -> ""
  in
  let siblings =
    List.filter_map
      (fun k ->
         let s =
           match String.rindex_opt k.name '.' with
           | Some i -> String.sub k.name 0 i
           | None -> ""
         in
         if s = section && section <> "" then Some k.name else None)
      registry
  in
  let hint =
    if siblings <> []
    then "expected one of: " ^ String.concat ", " siblings
    else
      "expected a key of: "
      ^ String.concat
          ", "
          (List.sort_uniq
             compare
             (List.map (fun k -> List.hd (String.split_on_char '.' k.name)) registry))
  in
  Printf.sprintf "unknown key %S (%s)" name hint
;;

let value_of_string key ~base ~append ~current s =
  let path = resolve_path key.kind ~base in
  match key.kind with
  | Template_tables | Rule_tables -> Error (key.name ^ " is TOML-only")
  | _ when append && not (is_list key.kind) ->
    Error (Printf.sprintf "%s is not a list, so it cannot be appended to" key.name)
  | String | Path | Exe -> Ok (Str (path s))
  | Bool ->
    (match s with
     | "true" -> Ok (Flag true)
     | "false" -> Ok (Flag false)
     | _ -> Error (Printf.sprintf "%s: expected true or false, found %S" key.name s))
  | Enum choices ->
    if List.mem s choices
    then Ok (Str s)
    else
      Error
        (Printf.sprintf "%s: expected one of %s, found %S" key.name (String.concat ", " choices) s)
  | Strings | Paths ->
    let item = path s in
    let before =
      match current with
      | Some (List l) -> l
      | _ -> []
    in
    if append then Ok (List (before @ [ item ])) else Ok (List (if s = "" then [] else [ item ]))
;;

let directive_key = function
  | "ignore" -> Some Gad.Config.Ignore
  | "rename" -> Some Rename
  | "ownership" -> Some Ownership
  | "nullable" -> Some Nullable
  | "mutability" -> Some Mutability
  | "dir" -> Some Dir
  | "parent" -> Some Parent
  | "layout" -> Some Layout
  | "error" -> Some Error
  | "representation" -> Some Representation
  | "min" -> Some Min
  | "max" -> Some Max
  | "one_of" -> Some OneOf
  | "non_empty" -> Some NonEmpty
  | "length" -> Some Length
  | "finite" -> Some Finite
  | _ -> None
;;

let directive_identifier s =
  let letter = function
    | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
    | _ -> false
  in
  s <> ""
  && letter s.[0]
  && String.for_all
       (function
         | '0' .. '9' -> true
         | c -> letter c)
       s
;;

let decimal_number s =
  String.for_all
    (function
      | '0' .. '9' | '+' | '-' | '.' | 'e' | 'E' -> true
      | _ -> false)
    s
  && Option.fold ~none:false ~some:Float.is_finite (float_of_string_opt s)
;;

let length_bounds s =
  let unsigned s =
    let s = String.trim s in
    let s = if String.starts_with ~prefix:"+" s then String.sub s 1 (String.length s - 1) else s in
    if
      s <> ""
      && String.for_all
           (function
             | '0' .. '9' -> true
             | _ -> false)
           s
    then Int64.of_string_opt ("0u" ^ s)
    else None
  in
  match String.split_on_char '.' s with
  | [ exact ] -> Option.is_some (unsigned exact)
  | [ low; ""; high ] ->
    (match unsigned low, unsigned high with
     | Some lo, Some hi -> Int64.unsigned_compare lo hi <= 0
     | _ -> false)
  | _ -> false
;;

let validate_directive (d : Gad.Config.directive) =
  let declaration, valid =
    match d.key with
    | Ignore -> true, true
    | Rename -> true, directive_identifier d.value
    | Ownership -> false, List.mem d.value [ "owned"; "borrowed"; "shared"; "weak" ]
    | Nullable -> false, true
    | Mutability -> false, List.mem d.value [ "read-only"; "writable" ]
    | Dir -> false, List.mem d.value [ "in"; "out"; "inout" ]
    | Parent -> false, directive_identifier d.value
    | Layout -> false, List.mem d.value [ "copy"; "view" ]
    | Error -> true, List.mem d.value [ "infer"; "status" ]
    | Representation -> true, List.mem d.value [ "value"; "identity" ]
    | Min | Max -> false, decimal_number d.value
    | Length -> false, length_bounds d.value
    | NonEmpty | Finite -> false, true
    | OneOf -> false, d.items <> []
  in
  (d.target = "" || ((not declaration) && directive_identifier d.target)) && valid
;;

let parse_rule ~source index table =
  let open Toml.Types in
  let key_text key =
    let text = Table.Key.to_string key in
    if String.starts_with ~prefix:"\"" text || String.starts_with ~prefix:"'" text
    then (
      match Toml.Parser.from_string ("key = " ^ text) with
      | `Ok table ->
        (match Table.find_opt (Table.Key.of_string "key") table with
         | Some (TString key) -> key
         | _ -> text)
      | `Error _ -> text)
    else text
  in
  let fields table =
    Table.fold (fun k v entries -> (key_text k, v) :: entries) table [] |> List.sort compare
  in
  let source = Printf.sprintf "%s: [[rule]] #%d" source (index + 1) in
  let rec directives prefix table =
    List.fold_right
      (fun (name, value) rest ->
         let* rest = rest in
         let name = prefix ^ name in
         match value with
         | TTable nested when Table.is_empty nested -> Error (name ^ " needs a directive value")
         | TTable nested ->
           Result.map (fun entries -> entries @ rest) (directives (name ^ ".") nested)
         | _ ->
           let key, target =
             match String.index_opt name '.' with
             | None -> name, ""
             | Some i -> String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1)
           in
           let* key = Option.to_result ~none:("unknown directive " ^ name) (directive_key key) in
           let number f = Printf.sprintf "%.17g" f in
           let* value, items =
             match key, value with
             | (Ignore | Nullable | NonEmpty | Finite), TBool b -> Ok (string_of_bool b, [])
             | (Ignore | Nullable | NonEmpty | Finite), _ -> Error (name ^ " expects a boolean")
             | (Min | Max | Length), TInt i -> Ok (string_of_int i, [])
             | (Min | Max), TFloat f -> Ok (number f, [])
             | Length, TArray (NodeInt [ low; high ]) -> Ok (Printf.sprintf "%d..%d" low high, [])
             | OneOf, TArray (NodeString items) -> Ok ("", items)
             | OneOf, TArray (NodeInt items) -> Ok ("", List.map string_of_int items)
             | OneOf, TArray (NodeFloat items) -> Ok ("", List.map number items)
             | OneOf, TArray (NodeBool items) -> Ok ("", List.map string_of_bool items)
             | OneOf, _ -> Error (name ^ " expects an array of values of one type")
             | _, TString s -> Ok (s, [])
             | _ -> Error (name ^ " expects a string")
           in
           let directive : Gad.Config.directive = { key; target; value; items } in
           if (target = "" && String.contains name '.') || not (validate_directive directive)
           then Error (Printf.sprintf "invalid directive %s = %S" name value)
           else Ok (directive :: rest))
      (fields table)
      (Ok [])
  in
  let parsed =
    match fields table with
    | [ ("select", TString select); ("set", TTable set) ] when String.trim select <> "" ->
      let* directives = directives "" set in
      if directives = []
      then Error "set must contain at least one directive"
      else Ok ({ select; directives; source = source ^ " (" ^ select ^ ")" } : rule)
    | _ -> Error "each [[rule]] needs a nonempty select string and a set table"
  in
  Result.map_error (fun message -> Printf.sprintf "rule #%d: %s" (index + 1) message) parsed
;;

let value_of_toml key ~base ~source (v : Toml.Types.value) =
  let open Toml.Types in
  let path = resolve_path key.kind ~base in
  match key.kind, v with
  | (String | Path | Exe), TString s -> Ok (Str (path s))
  | Bool, TBool b -> Ok (Flag b)
  | Enum choices, TString s ->
    if List.mem s choices
    then Ok (Str s)
    else Error (Printf.sprintf "expected one of %s, found %S" (String.concat ", " choices) s)
  | (Strings | Paths), TArray (NodeString l) -> Ok (List (List.map path l))
  | (Strings | Paths), TArray NodeEmpty -> Ok (List [])
  | Rule_tables, TArray (NodeTable tables) ->
    let* entries =
      List.fold_right
        (fun entry rest ->
           let* entry = entry in
           Result.map (List.cons entry) rest)
        (List.mapi (parse_rule ~source) tables)
        (Ok [])
    in
    Ok (Rules entries)
  | Rule_tables, TArray NodeEmpty -> Ok (Rules [])
  | Template_tables, TArray (NodeTable tables) ->
    let parse table =
      let fields = Table.fold (fun k v fields -> (Table.Key.to_string k, v) :: fields) table [] in
      let function_template, fields =
        match List.assoc_opt "kind" fields with
        | None -> false, fields
        | Some (TString "class") -> false, List.remove_assoc "kind" fields
        | Some (TString "function") -> true, List.remove_assoc "kind" fields
        | Some _ -> false, fields
      in
      match List.sort compare fields with
      | [ ("name", TString name); ("template", TString template) ]
        when name <> ""
             && (match name.[0] with
                 | 'A' .. 'Z' | 'a' .. 'z' | '_' -> true
                 | _ -> false)
             && String.for_all
                  (function
                    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
                    | _ -> false)
                  name
             && String.contains template '<'
             && String.ends_with ~suffix:">" template
             && String.for_all
                  (function
                    | 'a' .. 'z'
                    | 'A' .. 'Z'
                    | '0' .. '9'
                    | '_' | ':' | ',' | ' ' | '<' | '>' | '*' | '&' | '-' | '(' | ')' -> true
                    | _ -> false)
                  template ->
        Ok ({ name; template; function_template } : Gad.Config.Instantiation.body)
      | _ -> Error "each [[instantiate]] needs a concrete template and a C++ identifier as name"
    in
    let* entries =
      List.fold_right
        (fun table entries ->
           let* entry = parse table in
           Result.map (List.cons entry) entries)
        tables
        (Ok [])
    in
    let count key = List.length (List.sort_uniq String.compare (List.map key entries)) in
    if
      count (fun (e : Gad.Config.Instantiation.body) -> e.name) <> List.length entries
      || count (fun (e : Gad.Config.Instantiation.body) -> e.template) <> List.length entries
    then Error "repeated name or template"
    else Ok (Instantiations entries)
  | k, _ -> Error (Printf.sprintf "expected %s" (kind_text k))
;;

let rec leaves prefix (table : Toml.Types.table) =
  Toml.Types.Table.fold
    (fun k v acc ->
       let name = (if prefix = "" then "" else prefix ^ ".") ^ Toml.Types.Table.Key.to_string k in
       match v with
       | Toml.Types.TTable t -> leaves name t @ acc
       | _ -> (name, v) :: acc)
    table
    []
;;

let layer_config ~cwd (c : config_source) acc =
  let base = Filename.dirname (absolute ~base:cwd c.file) in
  let* root =
    match Toml.Parser.from_string c.text with
    | `Ok t -> Ok t
    | `Error (msg, loc) -> Error (Printf.sprintf "%s:%d:%d: %s" c.file loc.line loc.column msg)
  in
  List.fold_left
    (fun acc (name, v) ->
       let* acc = acc in
       match find_key name with
       | None -> Error (Printf.sprintf "%s: %s" c.file (unknown_key_message name))
       | Some key ->
         (match value_of_toml key ~base ~source:c.file v with
          | Ok value -> Ok (M.add name (value, Config c.file) acc)
          | Error e -> Error (Printf.sprintf "%s: %s: %s" c.file name e)))
    (Ok acc)
    (List.sort compare (leaves "" root))
;;

let layer_cli ~cwd sets acc =
  List.fold_left
    (fun acc arg ->
       let* acc = acc in
       match String.index_opt arg '=' with
       | None -> Error (Printf.sprintf "--set %s: expected key=value or key+=value" arg)
       | Some i ->
         let append = i > 0 && arg.[i - 1] = '+' in
         let name = String.sub arg 0 (if append then i - 1 else i) in
         let text = String.sub arg (i + 1) (String.length arg - i - 1) in
         let* key =
           Option.to_result
             ~none:(Printf.sprintf "--set %s: %s" arg (unknown_key_message name))
             (find_key name)
         in
         let current = Option.map fst (M.find_opt name acc) in
         let* value =
           Result.map_error
             (fun e -> "--set " ^ arg ^ ": " ^ e)
             (value_of_string key ~base:cwd ~append ~current text)
         in
         Ok (M.add name (value, Cli) acc))
    (Ok acc)
    sets
;;

let value_opt t name = Option.map fst (M.find_opt name t)

let string_opt t name =
  match value_opt t name with
  | Some (Str s) -> Some s
  | _ -> None
;;

let string t name =
  match string_opt t name with
  | Some s -> s
  | None -> invalid_arg ("Options.string: unset key " ^ name)
;;

let bool t name =
  match value_opt t name with
  | Some (Flag b) -> b
  | _ -> false
;;

let strings t name =
  match value_opt t name with
  | Some (List l) -> l
  | _ -> []
;;

let value_projections t =
  let parse entry : (Gad.Config.value_projection, string) result =
    let bad =
      Error
        (Printf.sprintf
           "frontend.cxx.value_projections: expected CLASS=EXTRACT[,RECONSTRUCT], found %S"
           entry)
    in
    match String.split_on_char '=' entry with
    | [ owner; conversion ] when String.trim owner <> "" ->
      let owner = String.trim owner in
      (match List.map String.trim (String.split_on_char ',' conversion) with
       | [ extract ] when extract <> "" -> Ok { owner; extract; reconstruct = None }
       | [ extract; reconstruct ] when extract <> "" && reconstruct <> "" ->
         Ok { owner; extract; reconstruct = Some reconstruct }
       | _ -> bad)
    | _ -> bad
  in
  List.fold_right
    (fun entry rest ->
       let* parsed = parse entry in
       Result.map (List.cons parsed) rest)
    (strings t "frontend.cxx.value_projections")
    (Ok [])
;;

let rule_entries key t =
  List.fold_right
    (fun entry rest ->
       let* () =
         let has sub =
           let n = String.length sub in
           let rec at i =
             i + n <= String.length entry && (String.sub entry i n = sub || at (i + 1))
           in
           at 0
         in
         let deletes = String.length entry > 1 && entry.[0] = '-' in
         if deletes || (String.contains entry ':' && has "=>")
         then Ok ()
         else Error (Printf.sprintf "%s: expected NAME: WHEN => FACTS or -NAME, found %S" key entry)
       in
       Result.map (List.cons entry) rest)
    (strings t key)
    (Ok [])
;;

let contract_entries key t =
  let bad entry =
    Error (Printf.sprintf "%s: expected DECLARATION#PARAMETER[#PATH]=FACTS, found %S" key entry)
  in
  List.fold_right
    (fun entry rest ->
       let* () =
         match String.split_on_char '=' entry with
         | [ target; facts ] when String.trim facts <> "" ->
           (match List.map String.trim (String.split_on_char '#' target) with
            | ([ d; p ] | [ d; p; _ ]) when d <> "" && p <> "" -> Ok ()
            | _ -> bad entry)
         | _ -> bad entry
       in
       Result.map (List.cons entry) rest)
    (strings t key)
    (Ok [])
;;

let direction_rules = rule_entries "frontend.cxx.direction_rules"
let direction_facts = contract_entries "frontend.cxx.direction_facts"
let exception_rules = rule_entries "frontend.cxx.exception_rules"
let exception_facts = contract_entries "frontend.cxx.exception_facts"
let consume_rules = rule_entries "frontend.cxx.consume_rules"
let consume_facts = contract_entries "frontend.cxx.consume_facts"
let pointer_rules = rule_entries "frontend.cxx.pointer_rules"
let ownership_rules = rule_entries "frontend.cxx.ownership_rules"
let ownership_facts = contract_entries "frontend.cxx.ownership_facts"
let pointer_facts = contract_entries "frontend.cxx.pointer_facts"
let callback_facts = contract_entries "frontend.cxx.callback_facts"

let identifier s =
  s <> ""
  && (match s.[0] with
      | 'a' .. 'z' | 'A' .. 'Z' -> true
      | _ -> false)
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> true
         | _ -> false)
       s
;;

let validate (t : t) =
  let* _ = value_projections t in
  let* _ = pointer_facts t in
  let* _ = callback_facts t in
  let* _ = pointer_rules t in
  let* _ = direction_facts t in
  let* _ = direction_rules t in
  let* _ = exception_facts t in
  let* _ = exception_rules t in
  let* _ = consume_facts t in
  let* _ = consume_rules t in
  let* _ = ownership_facts t in
  let* _ = ownership_rules t in
  let* _ = Option.to_result ~none:"backend.name is required" (string_opt t "backend.name") in
  let* name = Option.to_result ~none:"library.name is required" (string_opt t "library.name") in
  let* () =
    if identifier name
    then Ok ()
    else
      Error
        (Printf.sprintf
           "library.name: %S must start with a letter and use only letters, digits, `_` and `.`"
           name)
  in
  match string_opt t "input.header", string_opt t "input.compile_commands" with
  | None, None -> Error "one of input.header and input.compile_commands is required"
  | Some _, Some _ -> Error "input.header and input.compile_commands cannot both be set"
  | Some h, None ->
    (* a header's own directory is the default include root *)
    if value_opt t "input.include_roots" = None
    then Ok (M.add "input.include_roots" (List [ Filename.dirname h ], Default) t)
    else Ok t
  | None, Some _ ->
    if strings t "input.include_roots" = []
    then Error "input.include_roots is required with input.compile_commands"
    else Ok t
;;

let defaults =
  List.fold_left
    (fun acc k ->
       match k.default with
       | Some d -> M.add k.name (d, Default) acc
       | None -> acc)
    M.empty
    registry
;;

let resolve ~cwd ?config ~set () =
  let* with_config =
    match config with
    | Some c -> layer_config ~cwd c defaults
    | None -> Ok defaults
  in
  let* layered = layer_cli ~cwd set with_config in
  validate layered
;;

let resolve_file ~cwd ?config ~set () =
  match config with
  | None -> resolve ~cwd ~set ()
  | Some file ->
    (match In_channel.with_open_bin file In_channel.input_all with
     | exception Sys_error e -> Error e
     | text -> resolve ~cwd ~config:{ file; text } ~set ())
;;

let to_config t =
  let* value_projections = value_projections t in
  let* pointer_facts = pointer_facts t in
  let* callback_facts = callback_facts t in
  let* pointer_rules = pointer_rules t in
  let* direction_facts = direction_facts t in
  let* direction_rules = direction_rules t in
  let* exception_facts = exception_facts t in
  let* exception_rules = exception_rules t in
  let* consume_facts = consume_facts t in
  let* consume_rules = consume_rules t in
  let* ownership_facts = ownership_facts t in
  let* ownership_rules = ownership_rules t in
  let profile =
    match string t "frontend.cxx.profile" with
    | "none" -> Gad.Config.None
    | _ -> Gad.Config.Modern
  in
  let b = Gad.Config.Builder.create () in
  let root = Gad.Config.Builder.declare_settings b in
  let input =
    match string_opt t "input.header" with
    | Some h -> Gad.Config.Header h
    | None -> Gad.Config.CompileCommands (string t "input.compile_commands")
  in
  Gad.Config.Builder.define_settings
    b
    root
    { library = string t "library.name"
    ; input
    ; flags = strings t "input.flags"
    ; include_roots = strings t "input.include_roots"
    ; exclude_namespaces = strings t "input.exclude_namespaces"
    ; exception_names =
        (match string t "frontend.cxx.exception_names" with
         | "hardcoded" -> Gad.Config.Hardcoded
         | "prefer-rtti" -> PreferRtti
         | "rtti" -> Rtti
         | _ -> PreferHardcoded)
    };
  let identity_types = strings t "frontend.cxx.identity_types" in
  let value_types = strings t "frontend.cxx.value_types" in
  if identity_types <> [] || value_types <> [] || value_projections <> []
  then (
    let records = Gad.Config.Builder.declare_record_options b in
    Gad.Config.Builder.define_record_options
      b
      records
      { identity_types; value_types; value_projections });
  if
    pointer_facts <> []
    || pointer_rules <> []
    || callback_facts <> []
    || ownership_facts <> []
    || direction_facts <> []
    || direction_rules <> []
    || exception_facts <> []
    || exception_rules <> []
    || consume_facts <> []
    || consume_rules <> []
    || ownership_rules <> []
    || profile <> Gad.Config.Modern
  then (
    let contracts = Gad.Config.Builder.declare_contract_options b in
    Gad.Config.Builder.define_contract_options
      b
      contracts
      { pointer_facts
      ; pointer_rules
      ; callback_facts
      ; ownership_facts
      ; ownership_rules
      ; direction_facts
      ; direction_rules
      ; exception_facts
      ; exception_rules
      ; consume_facts
      ; consume_rules
      ; profile
      });
  (match value_opt t "instantiate" with
   | Some (Instantiations entries) ->
     List.iter
       (fun entry ->
          let ticket = Gad.Config.Builder.declare_instantiation b in
          Gad.Config.Builder.define_instantiation b ticket entry)
       entries
   | _ -> ());
  (match value_opt t "rule" with
   | Some (Rules rules) ->
     List.iter
       (fun rule ->
          let ticket = Gad.Config.Builder.declare_rule b in
          Gad.Config.Builder.define_rule b ticket rule)
       rules
   | _ -> ());
  Result.map_error (String.concat "; ") (Gad.Config.Builder.finish b ~root)
;;

let toml_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
        Buffer.add_string b (Printf.sprintf "\\u%04X" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b
;;

let rule_set (rule : rule) =
  let key_name = function
    | Gad.Config.Ignore -> "ignore"
    | Rename -> "rename"
    | Ownership -> "ownership"
    | Nullable -> "nullable"
    | Mutability -> "mutability"
    | Dir -> "dir"
    | Parent -> "parent"
    | Layout -> "layout"
    | Error -> "error"
    | Representation -> "representation"
    | Min -> "min"
    | Max -> "max"
    | OneOf -> "one_of"
    | NonEmpty -> "non_empty"
    | Length -> "length"
    | Finite -> "finite"
  in
  let entry (d : Gad.Config.directive) =
    let key = key_name d.key ^ if d.target = "" then "" else "." ^ d.target in
    let value =
      match d.key with
      | Ignore | Nullable | NonEmpty | Finite -> d.value
      | OneOf -> "[" ^ String.concat ", " (List.map toml_string d.items) ^ "]"
      | _ -> toml_string d.value
    in
    toml_string key ^ " = " ^ value
  in
  "{ " ^ String.concat ", " (List.map entry rule.directives) ^ " }"
;;

let toml_value = function
  | Rules rules ->
    "["
    ^ String.concat
        ", "
        (List.map
           (fun (rule : rule) ->
              Printf.sprintf "{ select = %s, set = %s }" (toml_string rule.select) (rule_set rule))
           rules)
    ^ "]"
  | Str s -> toml_string s
  | Flag b -> string_of_bool b
  | List l -> "[" ^ String.concat ", " (List.map toml_string l) ^ "]"
  | Instantiations entries ->
    "["
    ^ String.concat
        ", "
        (List.map
           (fun (e : Gad.Config.Instantiation.body) ->
              Printf.sprintf
                "{ template = %s, name = %s%s }"
                (toml_string e.template)
                (toml_string e.name)
                (if e.function_template then {|, kind = "function"|} else ""))
           entries)
    ^ "]"
;;

let source_text = function
  | Default -> "default"
  | Config f -> "config " ^ f
  | Cli -> "command line"
;;

let describe t =
  String.concat
    ""
    (List.filter_map
       (fun k ->
          Option.map
            (fun (v, s) -> Printf.sprintf "%s = %s  # %s\n" k.name (toml_value v) (source_text s))
            (M.find_opt k.name t))
       registry)
;;

let to_toml t =
  let section name =
    match String.rindex_opt name '.' with
    | Some i -> String.sub name 0 i
    | None -> ""
  in
  let leaf name =
    match String.rindex_opt name '.' with
    | Some i -> String.sub name (i + 1) (String.length name - i - 1)
    | None -> name
  in
  let buf = Buffer.create 256 in
  Buffer.add_string buf "# Resolved by xport (output.emit_config); paths are absolute.\n";
  let current = ref "" in
  List.iter
    (fun k ->
       match M.find_opt k.name t with
       | None -> ()
       | Some (Rules rules, _) ->
         List.iter
           (fun (rule : rule) ->
              Printf.bprintf
                buf
                "\n[[rule]]\nselect = %s\nset = %s\n"
                (toml_string rule.select)
                (rule_set rule))
           rules
       | Some (Instantiations entries, _) ->
         List.iter
           (fun (e : Gad.Config.Instantiation.body) ->
              Printf.bprintf
                buf
                "\n[[instantiate]]\ntemplate = %s\nname = %s\n"
                (toml_string e.template)
                (toml_string e.name);
              if e.function_template then Buffer.add_string buf "kind = \"function\"\n")
           entries
       | Some (v, _) ->
         if section k.name <> !current
         then (
           current := section k.name;
           Buffer.add_string buf (Printf.sprintf "\n[%s]\n" !current));
         Buffer.add_string buf (Printf.sprintf "%s = %s\n" (leaf k.name) (toml_value v)))
    registry;
  Buffer.contents buf
;;

let help () =
  let key_width = List.fold_left (fun w k -> max w (String.length k.name)) 0 registry in
  String.concat
    ""
    (List.map
       (fun k ->
          Printf.sprintf
            "  %-*s %-22s %s%s\n"
            key_width
            k.name
            (kind_text k.kind)
            k.doc
            (match k.default with
             | Some d -> Printf.sprintf " [default %s]" (toml_value d)
             | None -> ""))
       registry)
;;
