open Ast

let rec ty_str = function
  | TApp (n, [], _) -> n
  | TApp (n, args, _) -> String.concat " " (n :: List.map ty_atom args)
  | TVar (v, _) -> v
  | TTuple (ts, _) -> "(" ^ String.concat ", " (List.map ty_str ts) ^ ")"

and ty_atom = function
  | TApp (_, _ :: _, _) as t -> "(" ^ ty_str t ^ ")"
  | t -> ty_str t
;;

let fields_str fs =
  "{ " ^ String.concat ", " (List.map (fun f -> f.fname ^ " : " ^ ty_str f.fty) fs) ^ " }"
;;

let variant_str v =
  match v.vpayload with
  | PPos [] -> v.vname
  | PPos ts -> v.vname ^ " " ^ String.concat " " (List.map ty_atom ts)
  | PNamed fs -> v.vname ^ " " ^ fields_str fs
;;

let print (f : file) =
  let b = Buffer.create 256 in
  Buffer.add_string b ("schema " ^ f.sname ^ "\n");
  List.iter (fun (i, _) -> Buffer.add_string b ("\nimport " ^ i)) f.imports;
  List.iter
    (function
      | Data { dname; params; body; _ } ->
        let head = String.concat " " (dname :: params) in
        let rhs =
          match body with
          | Record fs -> fields_str fs
          | Sum vs -> String.concat " | " (List.map variant_str vs)
        in
        Buffer.add_string b ("\ndata " ^ head ^ " = " ^ rhs ^ "\n")
      | Node { nname; fields; acyclic; _ } ->
        Buffer.add_string b ("\nnode " ^ nname ^ " = " ^ fields_str fields ^ "\n");
        List.iter (fun (f, _) -> Buffer.add_string b ("  acyclic " ^ f ^ "\n")) acyclic)
    f.decls;
  Buffer.add_string b ("\nroot " ^ fst f.root ^ "\n");
  Buffer.contents b
;;
