open Gdecl_schema
open Gdecl_rt
module C = Conv
module Command = Core.Command
module P = Path

let json_int i = `Intlit (Int64.to_string i)

let json_string path s =
  if not (String.is_valid_utf_8 s) then C.fail path "expected UTF-8 text";
  `String s
;;

let tagged name value = `Assoc [ name, value ]

let rec dump_value schema ref_id env ty path value : Yojson.Safe.t =
  let dump = dump_value schema ref_id env in
  let tuple types items path =
    `List (List.mapi (fun i (ty, v) -> dump ty (P.index i path) v) (List.combine types items))
  in
  match ty with
  | TInt ->
    (match value with
     | Value.Int i -> json_int i
     | v -> C.fail path "expected Int, found %s" (Value.describe v))
  | TFloat ->
    let f = C.float path value in
    if Float.is_finite f
    then `Float f
    else
      tagged "$float" (`String (if Float.is_nan f then "nan" else if f > 0. then "inf" else "-inf"))
  | TBool -> `Bool (C.bool path value)
  | TString -> json_string path (C.string path value)
  | TBytes ->
    let bytes = C.bytes path value in
    let hex = Buffer.create (2 * String.length bytes) in
    String.iter (fun byte -> Printf.bprintf hex "%02x" (Char.code byte)) bytes;
    tagged "$bytes" (`String (Buffer.contents hex))
  | TList inner -> `List (C.list (dump inner) path value)
  | TOption inner ->
    (match C.option (dump inner) path value with
     | None -> `Null
     | Some item -> tagged "some" item)
  | TTuple types ->
    let items = C.items ~what:"tuple" path (List.length types) value in
    tuple types items path
  | TRef name -> `Int (ref_id name path value)
  | TVar name -> (List.assoc name env) path value
  | TData (name, args) ->
    let data = Option.get (find_data schema name) in
    let env = List.map2 (fun param arg -> param, dump arg) data.d_params args in
    let fields = dump_fields schema ref_id env in
    (match data.d_body with
     | Record fs -> `Assoc (fields fs path (C.items ~what:name path (List.length fs) value))
     | Sum variants ->
       let tag, items = C.variant ~name ~count:(List.length variants) path value in
       let ctor = List.nth variants tag in
       let path = P.field ctor.v_name path in
       let payload =
         match ctor.v_payload with
         | Named fs ->
           let items = C.arity ~ctor:ctor.v_name ~expected:(List.length fs) path items in
           `Assoc (fields fs path items)
         | Pos ts ->
           let items = C.arity ~ctor:ctor.v_name ~expected:(List.length ts) path items in
           tuple ts items path
       in
       `Assoc [ "constructor", `String ctor.v_name; "payload", payload ])

and dump_fields schema ref_id env fields path items =
  List.map2
    (fun (name, ty) v -> name, dump_value schema ref_id env ty (P.field name path) v)
    fields
    items
;;

let dump_document schema value ~on_ref =
  let root, nodes = C.document ~schema:schema.name value in
  let types = Array.of_list schema.nodes in
  let names = Array.map (fun node -> node.n_name) types in
  let tags = Array.mapi (C.node_tag ~count:(Array.length types)) nodes in
  let ref_id name = C.node_ref ~tags ~names ~expected:(Option.get (node_index schema name)) in
  let root = ref_id schema.root (P.root "root") root in
  let fields =
    Array.mapi
      (fun id node ->
         let ty = types.(tags.(id)) in
         let path = P.root (Printf.sprintf "%s#%d" ty.n_name id) in
         let items = C.node ~fields:(List.length ty.n_fields) path node in
         let ref_id name path value =
           let target = ref_id name path value in
           on_ref id path target;
           target
         in
         dump_fields schema ref_id [] ty.n_fields path items)
      nodes
  in
  Array.iteri
    (fun tag ty ->
       if ty.n_acyclic <> []
       then (
         let ids = List.filter (fun id -> tags.(id) = tag) (List.init (Array.length tags) Fun.id) in
         List.iter
           (fun field ->
              let next id =
                match List.assoc field fields.(id) with
                | `Int target | `Assoc [ ("some", `Int target) ] -> [ target ]
                | `List targets ->
                  List.map
                    (function
                      | `Int target -> target
                      | _ -> assert false)
                    targets
                | `Null -> []
                | _ -> assert false
              in
              match Acyclic.messages ~type_name:ty.n_name ~field ~id:Fun.id ~next ids with
              | [] -> ()
              | messages -> raise (C.Many messages))
           ty.n_acyclic))
    types;
  let json_nodes =
    Array.mapi
      (fun id fields ->
         `Assoc [ "id", `Int id; "type", `String names.(tags.(id)); "fields", `Assoc fields ])
      fields
  in
  let json : Yojson.Safe.t =
    `Assoc
      [ "schema", `String schema.name
      ; "root", `Int root
      ; "nodes", `List (Array.to_list json_nodes)
      ]
  in
  json, root, Array.map (Array.get names) tags
;;

type format =
  | Json
  | Dot

let render format schema value =
  let edges = ref [] in
  let on_ref =
    match format with
    | Json -> fun _ _ _ -> ()
    | Dot -> fun source path target -> edges := (source, P.render path, target) :: !edges
  in
  let json, root, names = dump_document schema value ~on_ref in
  match format with
  | Json -> print_endline (Yojson.Safe.pretty_to_string json)
  | Dot ->
    print_endline "digraph gdecl {";
    Array.iteri
      (fun id name ->
         Printf.printf
           "  n%d [label=\"%s #%d\"%s];\n"
           id
           name
           id
           (if id = root then ", peripheries=2" else ""))
      names;
    List.iter
      (fun (source, path, target) ->
         Printf.printf "  n%d -> n%d [label=\"%s\"];\n" source target path)
      (List.rev !edges);
    print_endline "}"
;;

let read path = In_channel.with_open_bin path In_channel.input_all

let fail message =
  prerr_endline message;
  exit 1
;;

let query format schema_path data_path =
  try
    let decode =
      match Filename.extension data_path with
      | ".cbor" -> Value_cbor.of_string
      | ".sexp" -> Value_sexp.of_string
      | _ -> fail (data_path ^ ": expected a .cbor or .sexp file")
    in
    let schema = Gdecl.Check.of_string (read schema_path) in
    match decode (read data_path) with
    | Error error -> fail (data_path ^ ": " ^ error)
    | Ok value -> render format schema value
  with
  | Gdecl.Loc.Error (loc, message) ->
    fail (Gdecl.Loc.to_string ~file:schema_path loc ^ ": " ^ message)
  | C.Error (path, message) -> fail (data_path ^ ": " ^ P.render path ^ ": " ^ message)
  | C.Many messages -> fail (data_path ^ ":\n" ^ String.concat "\n" messages)
  | Sys_error message -> fail message
;;

let formats = Command.Arg_type.of_alist_exn [ "json", Json; "dot", Dot ]

let () =
  Command_unix.run
    (Command.basic
       ~summary:"print a GDecl document as JSON or Graphviz"
       (let%map_open.Command format =
          flag "--format" ~full_flag_required:() (required formats) ~doc:"FORMAT json or dot"
        and schema_path = anon ("SCHEMA.gdecl" %: string)
        and data_path = anon ("DATA" %: string) in
        fun () -> query format schema_path data_path))
;;
