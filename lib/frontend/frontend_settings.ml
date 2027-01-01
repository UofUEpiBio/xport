let ( let* ) = Result.bind

type Settings.payload +=
  | Rules of Gad.Config.Rule.body list
  | Instantiations of Gad.Config.Instantiation.body list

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
      else Ok ({ select; directives; source = source ^ " (" ^ select ^ ")" } : Gad.Config.Rule.body)
    | _ -> Error "each [[rule]] needs a nonempty select string and a set table"
  in
  Result.map_error (fun message -> Printf.sprintf "rule #%d: %s" (index + 1) message) parsed
;;

let parse_rules ~source tables =
  let* entries =
    List.fold_right
      (fun entry rest ->
         let* entry = entry in
         Result.map (List.cons entry) rest)
      (List.mapi (parse_rule ~source) tables)
      (Ok [])
  in
  Ok (Rules entries)
;;

let parse_instantiations ~source:_ tables =
  let open Toml.Types in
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
;;

let rule_set (rule : Gad.Config.Rule.body) =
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
      | OneOf -> "[" ^ String.concat ", " (List.map Settings.toml_string d.items) ^ "]"
      | _ -> Settings.toml_string d.value
    in
    Settings.toml_string key, value
  in
  Settings.inline_table (List.map entry rule.directives)
;;

let print_rules = function
  | Rules rules ->
    List.map
      (fun (rule : Gad.Config.Rule.body) ->
         [ "select", Settings.toml_string rule.select; "set", rule_set rule ])
      rules
  | _ -> []
;;

let print_instantiations = function
  | Instantiations entries ->
    List.map
      (fun (e : Gad.Config.Instantiation.body) ->
         [ "template", Settings.toml_string e.template; "name", Settings.toml_string e.name ]
         @ if e.function_template then [ "kind", {|"function"|} ] else [])
      entries
  | _ -> []
;;

let rule_tables = Settings.Table_array { parse = parse_rules; print = print_rules }

let instantiation_tables =
  Settings.Table_array { parse = parse_instantiations; print = print_instantiations }
;;

let keys =
  let key = Settings.key in
  [ key "rule" rule_tables "declaration directives (TOML array of tables)"
  ; key
      "instantiate"
      instantiation_tables
      "class and function templates to instantiate (TOML array of tables)"
  ; key
      "library.name"
      Settings.String
      "names the export shim files and the consumer library; a letter, then letters, digits, _ or ."
  ; key
      "input.header"
      Settings.Path
      "the provider's header (single-header mode); one of header / compile_commands"
  ; key
      "input.compile_commands"
      Settings.Path
      "a compile_commands.json; one of header / compile_commands"
  ; key "input.flags" Settings.Strings ~default:(Settings.List []) "extra compiler flags"
  ; key
      "input.include_roots"
      Settings.Paths
      "declarations are taken from files under these (default: the header's directory; required \
       with compile_commands)"
  ; key
      "input.exclude_namespaces"
      Settings.Strings
      ~default:(Settings.List [ "detail"; "internal" ])
      "namespaces whose declarations are left out"
  ; key
      "frontend.name"
      (Settings.Enum [ "cxx" ])
      ~default:(Settings.Str "cxx")
      "the provider-side frontend"
  ; key
      "frontend.exe"
      Settings.Exe
      ~default:(Settings.Str "xport-frontend-cxx")
      "the frontend executable (a path, or a name looked up on PATH)"
  ; key
      "frontend.cxx.exception_names"
      (Settings.Enum [ "hardcoded"; "prefer-hardcoded"; "prefer-rtti"; "rtti" ])
      ~default:(Settings.Str "prefer-hardcoded")
      "where the export shim takes a provider exception's type name from: hardcoded (the GAD's \
       names, no RTTI code), prefer-hardcoded (RTTI only when just std::exception matched), \
       prefer-rtti, rtti (an export shim compiled without RTTI is an error)"
  ; key "frontend.cxx.identity_types" Settings.Strings "qualified C++ records to expose as handles"
  ; key "frontend.cxx.value_types" Settings.Strings "qualified C++ aggregates to expose as values"
  ; key
      "frontend.cxx.value_projections"
      Settings.Strings
      "value conversions of the form CLASS=EXTRACT[,RECONSTRUCT]"
  ; key
      "frontend.cxx.pointer_facts"
      Settings.Strings
      "pointer contract facts a signature leaves open: DECLARATION#PARAMETER[#PATH]=FACTS"
  ; key
      "frontend.cxx.pointer_rules"
      Settings.Strings
      "pointer rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.ownership_facts"
      Settings.Strings
      "ownership facts a result leaves open: \
       DECLARATION#return=parent:self|static|unknown|param:NAME or ownership:owned"
  ; key
      "frontend.cxx.ownership_rules"
      Settings.Strings
      "ownership rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.direction_facts"
      Settings.Strings
      "direction facts a parameter leaves open: DECLARATION#PARAMETER=direction:in|out|inout"
  ; key
      "frontend.cxx.direction_rules"
      Settings.Strings
      "direction rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.exception_facts"
      Settings.Strings
      "exception facts for a function: DECLARATION#function=reporting:exceptions|status"
  ; key
      "frontend.cxx.exception_rules"
      Settings.Strings
      "exception rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.consume_facts"
      Settings.Strings
      "class argument facts: DECLARATION#PARAMETER=nullable:true|false (transfer and writable \
       restate the type)"
  ; key
      "frontend.cxx.consume_rules"
      Settings.Strings
      "consume rules of the form NAME: WHEN => FACTS"
  ; key
      "frontend.cxx.callback_facts"
      Settings.Strings
      "callback contracts the provider's signature leaves open: \
       DECLARATION#PARAMETER[#PATH]=invocation:calling_thread|any_thread"
  ; key
      "frontend.cxx.profile"
      (Settings.Enum [ "modern"; "none" ])
      ~default:(Settings.Str "modern")
      "the built-in contract rules of every client (a *_rules entry edits one by name: NAME: ... \
       replaces it, -NAME deletes it): modern, none (no built-in rules)"
  ]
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
    (Settings.strings t "frontend.cxx.value_projections")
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
    (Settings.strings t key)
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
    (Settings.strings t key)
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

let check t =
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
  let* name =
    Option.to_result ~none:"library.name is required" (Settings.string_opt t "library.name")
  in
  let* () =
    if identifier name
    then Ok ()
    else
      Error
        (Printf.sprintf
           "library.name: %S must start with a letter and use only letters, digits, `_` and `.`"
           name)
  in
  match Settings.string_opt t "input.header", Settings.string_opt t "input.compile_commands" with
  | None, None -> Error "one of input.header and input.compile_commands is required"
  | Some _, Some _ -> Error "input.header and input.compile_commands cannot both be set"
  | Some h, None ->
    (* a header's own directory is the default include root *)
    if not (Settings.mem t "input.include_roots")
    then Ok (Settings.set_default t "input.include_roots" (List [ Filename.dirname h ]))
    else Ok t
  | None, Some _ ->
    if Settings.strings t "input.include_roots" = []
    then Error "input.include_roots is required with input.compile_commands"
    else Ok t
;;

let section = { Settings.keys; check }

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
    match Settings.string t "frontend.cxx.profile" with
    | "none" -> Gad.Config.None
    | _ -> Gad.Config.Modern
  in
  let b = Gad.Config.Builder.create () in
  let root = Gad.Config.Builder.declare_settings b in
  let input =
    match Settings.string_opt t "input.header" with
    | Some h -> Gad.Config.Header h
    | None -> Gad.Config.CompileCommands (Settings.string t "input.compile_commands")
  in
  Gad.Config.Builder.define_settings
    b
    root
    { library = Settings.string t "library.name"
    ; input
    ; flags = Settings.strings t "input.flags"
    ; include_roots = Settings.strings t "input.include_roots"
    ; exclude_namespaces = Settings.strings t "input.exclude_namespaces"
    ; exception_names =
        (match Settings.string t "frontend.cxx.exception_names" with
         | "hardcoded" -> Gad.Config.Hardcoded
         | "prefer-rtti" -> PreferRtti
         | "rtti" -> Rtti
         | _ -> PreferHardcoded)
    };
  let identity_types = Settings.strings t "frontend.cxx.identity_types" in
  let value_types = Settings.strings t "frontend.cxx.value_types" in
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
  (match Settings.tables t "instantiate" with
   | Some (Instantiations entries) ->
     List.iter
       (fun entry ->
          let ticket = Gad.Config.Builder.declare_instantiation b in
          Gad.Config.Builder.define_instantiation b ticket entry)
       entries
   | _ -> ());
  (match Settings.tables t "rule" with
   | Some (Rules rules) ->
     List.iter
       (fun rule ->
          let ticket = Gad.Config.Builder.declare_rule b in
          Gad.Config.Builder.define_rule b ticket rule)
       rules
   | _ -> ());
  Result.map_error (String.concat "; ") (Gad.Config.Builder.finish b ~root)
;;
