let ( let* ) = Result.bind

type payload = ..

type codec =
  { parse : source:string -> Toml.Types.table list -> (payload, string) result
  ; print : payload -> (string * string) list list
  }

type value =
  | Str of string
  | Flag of bool
  | List of string list
  | Tables of codec * payload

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
  | Table_array of codec

type key =
  { name : string
  ; kind : kind
  ; default : value option
  ; doc : string
  }

module M = Map.Make (String)

type t =
  { keys : key list
  ; values : (value * source) M.t
  }

type section =
  { keys : key list
  ; check : t -> (t, string) result
  }

type config_source =
  { file : string
  ; text : string
  }

let key ?default name kind doc = { name; kind; default; doc }
let find_key keys name = List.find_opt (fun k -> k.name = name) keys

let kind_text = function
  | String -> "string"
  | Path -> "path"
  | Exe -> "program"
  | Bool -> "true or false"
  | Enum l -> String.concat " | " l
  | Strings -> "list of strings"
  | Paths -> "list of paths"
  | Table_array _ -> "array of tables"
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

let unknown_key_message keys name =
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
      keys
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
             (List.map (fun k -> List.hd (String.split_on_char '.' k.name)) keys))
  in
  Printf.sprintf "unknown key %S (%s)" name hint
;;

let value_of_string key ~base ~append ~current s =
  let path = resolve_path key.kind ~base in
  match key.kind with
  | Table_array _ -> Error (key.name ^ " is TOML-only")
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
  | Table_array codec, TArray (NodeTable tables) ->
    Result.map (fun payload -> Tables (codec, payload)) (codec.parse ~source tables)
  | Table_array codec, TArray NodeEmpty ->
    Result.map (fun payload -> Tables (codec, payload)) (codec.parse ~source [])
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

let layer_config keys ~cwd (c : config_source) acc =
  let base = Filename.dirname (absolute ~base:cwd c.file) in
  let* root =
    match Toml.Parser.from_string c.text with
    | `Ok t -> Ok t
    | `Error (msg, loc) -> Error (Printf.sprintf "%s:%d:%d: %s" c.file loc.line loc.column msg)
  in
  List.fold_left
    (fun acc (name, v) ->
       let* acc = acc in
       match find_key keys name with
       | None -> Error (Printf.sprintf "%s: %s" c.file (unknown_key_message keys name))
       | Some key ->
         (match value_of_toml key ~base ~source:c.file v with
          | Ok value -> Ok (M.add name (value, Config c.file) acc)
          | Error e -> Error (Printf.sprintf "%s: %s: %s" c.file name e)))
    (Ok acc)
    (List.sort compare (leaves "" root))
;;

let layer_cli keys ~cwd sets acc =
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
             ~none:(Printf.sprintf "--set %s: %s" arg (unknown_key_message keys name))
             (find_key keys name)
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

let value_opt t name = Option.map fst (M.find_opt name t.values)
let mem t name = M.mem name t.values
let set_default t name value = { t with values = M.add name (value, Default) t.values }

let string_opt t name =
  match value_opt t name with
  | Some (Str s) -> Some s
  | _ -> None
;;

let string t name =
  match string_opt t name with
  | Some s -> s
  | None -> invalid_arg ("Settings.string: unset key " ^ name)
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

let tables t name =
  match value_opt t name with
  | Some (Tables (_, payload)) -> Some payload
  | _ -> None
;;

let defaults keys =
  List.fold_left
    (fun acc k ->
       match k.default with
       | Some d -> M.add k.name (d, Default) acc
       | None -> acc)
    M.empty
    keys
;;

let keys_of sections = List.concat_map (fun s -> s.keys) sections

let resolve ~sections ~cwd ?config ~set () =
  let keys = keys_of sections in
  let* with_config =
    match config with
    | Some c -> layer_config keys ~cwd c (defaults keys)
    | None -> Ok (defaults keys)
  in
  let* values = layer_cli keys ~cwd set with_config in
  List.fold_left (fun t section -> Result.bind t section.check) (Ok { keys; values }) sections
;;

let resolve_file ~sections ~cwd ?config ~set () =
  match config with
  | None -> resolve ~sections ~cwd ~set ()
  | Some file ->
    (match In_channel.with_open_bin file In_channel.input_all with
     | exception Sys_error e -> Error e
     | text -> resolve ~sections ~cwd ~config:{ file; text } ~set ())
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

let inline_table fields =
  "{ " ^ String.concat ", " (List.map (fun (k, v) -> k ^ " = " ^ v) fields) ^ " }"
;;

let toml_value = function
  | Tables (codec, payload) ->
    "[" ^ String.concat ", " (List.map inline_table (codec.print payload)) ^ "]"
  | Str s -> toml_string s
  | Flag b -> string_of_bool b
  | List l -> "[" ^ String.concat ", " (List.map toml_string l) ^ "]"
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
            (M.find_opt k.name t.values))
       t.keys)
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
       match M.find_opt k.name t.values with
       | None -> ()
       | Some (Tables (codec, payload), _) ->
         List.iter
           (fun fields ->
              Printf.bprintf buf "\n[[%s]]\n" k.name;
              List.iter (fun (name, v) -> Printf.bprintf buf "%s = %s\n" name v) fields)
           (codec.print payload)
       | Some (v, _) ->
         if section k.name <> !current
         then (
           current := section k.name;
           Buffer.add_string buf (Printf.sprintf "\n[%s]\n" !current));
         Buffer.add_string buf (Printf.sprintf "%s = %s\n" (leaf k.name) (toml_value v)))
    t.keys;
  Buffer.contents buf
;;

let help ~sections =
  let keys = keys_of sections in
  let key_width = List.fold_left (fun w k -> max w (String.length k.name)) 0 keys in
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
       keys)
;;
