open Gad

let qualified scope name = String.concat "::" (scope @ [ name ])
let class_id c = "class_" ^ string_of_int (Class.node_id c)
let struct_id s = "struct_" ^ string_of_int (Struct.node_id s)
let enum_id e = "enum_" ^ string_of_int (Enum.node_id e)

let quoted s =
  let buffer = Buffer.create (String.length s + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (function
      | ('"' | '\\') as c ->
        Buffer.add_char buffer '\\';
        Buffer.add_char buffer c
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> ()
      | c -> Buffer.add_char buffer c)
    s;
  Buffer.add_char buffer '"';
  Buffer.contents buffer
;;

let dependencies types =
  let seen = Hashtbl.create 16 in
  let rec visit ty =
    if Hashtbl.mem seen (Type.node_id ty)
    then []
    else (
      Hashtbl.add seen (Type.node_id ty) ();
      match Type.kind ty with
      | Handle c -> [ class_id c ]
      | Struct s -> [ struct_id s ]
      | Enum e -> [ enum_id e ]
      | Optional t | Pointer (t, _) | Array (t, _) | Accessor t -> visit t
      | Variant ts | Tuple ts -> List.concat_map visit ts
      | Callback (ret, args) -> List.concat_map visit (ret :: args)
      | Unit | Scalar _ | String -> [])
  in
  List.concat_map visit types |> List.sort_uniq String.compare
;;

let function_names functions =
  let names =
    List.map (fun f -> Function.name f ^ "()") functions |> List.sort_uniq String.compare
  in
  let lines, last =
    List.fold_left
      (fun (lines, line) name ->
         if line = ""
         then lines, name
         else if String.length line + String.length name + 2 > 64
         then line :: lines, name
         else lines, line ^ ", " ^ name)
      ([], "")
      names
  in
  if last = "" then "" else "\n\n" ^ String.concat "\n" (List.rev (last :: lines))
;;

let signature_types f =
  (Function.ret f).ty :: List.map (fun (p : param) -> p.ty.ty) (Function.params f)
;;

let generate graph =
  let api = Graph.root graph in
  let buffer = Buffer.create 4096 in
  let print fmt = Printf.bprintf buffer fmt in
  let node id name = print "  %s [label=%s];\n" id (quoted name) in
  let uses id bases types =
    dependencies types
    |> List.iter (fun target ->
      if target <> id && not (List.mem target bases)
      then print "  %s -> %s [style=dashed];\n" id target)
  in
  print
    "digraph api {\n  graph [label=%s, labelloc=t];\n  node [shape=box];\n"
    (quoted (Api.library api ^ " API"));
  List.iter
    (fun c ->
       let id = class_id c in
       let members = Class.ctors c @ Class.methods c @ Class.accessors c in
       node id (qualified (Class.scope c) (Class.name c) ^ function_names members);
       let bases = List.map class_id (Class.bases c) in
       List.iter (fun base -> print "  %s -> %s [arrowhead=empty];\n" id base) bases;
       uses id bases (List.concat_map signature_types members))
    (Api.classes api);
  List.iter
    (fun s ->
       let id = struct_id s in
       node id ("«struct»\n" ^ qualified (Struct.scope s) (Struct.name s));
       uses id [] (List.map (fun (f : field) -> f.ty) (Struct.fields s)))
    (Api.structs api);
  List.iter
    (fun e -> node (enum_id e) ("«enum»\n" ^ qualified (Enum.scope e) (Enum.name e)))
    (Api.enums api);
  let modules = Hashtbl.create 8 in
  List.iter
    (fun f ->
       let scope = Function.scope f in
       let functions = Option.value ~default:[] (Hashtbl.find_opt modules scope) in
       Hashtbl.replace modules scope (f :: functions))
    (Api.functions api);
  Hashtbl.to_seq modules
  |> List.of_seq
  |> List.sort (fun (a, _) (b, _) -> compare a b)
  |> List.iteri (fun index (scope, functions) ->
    let id = "functions_" ^ string_of_int index in
    let title = if scope = [] then "Free functions" else qualified scope "functions" in
    node id (title ^ function_names functions);
    uses id [] (List.concat_map signature_types functions));
  print "}\n";
  Buffer.contents buffer
;;
