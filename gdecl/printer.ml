(* Canonical text for an AST. [Parser.file_of_string (print f)] is [f] up to locations.
   Binary operators are always parenthesised, so no precedence rules are needed to read it back. *)
open Ast

(* A string literal in GDecl source syntax (the lexer's escapes). *)
let escape s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f ->
          Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let rec ty_str = function
  | TApp (n, [], _) -> n
  | TApp (n, args, _) -> String.concat " " (n :: List.map ty_atom args)
  | TVar (v, _) -> v
  | TTuple (ts, _) -> "(" ^ String.concat ", " (List.map ty_str ts) ^ ")"

and ty_atom = function TApp (_, _ :: _, _) as t -> "(" ^ ty_str t ^ ")" | t -> ty_str t

let op_str = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Eq -> "=="
  | Ne -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | And -> "&&"
  | Or -> "||"

(* An operand that can follow a prefix operator or a `.` without further parentheses. *)
let rec expr_str = function
  | Int (i, _) ->
      if Int64.compare i 0L < 0 then "(" ^ Int64.to_string i ^ ")" else Int64.to_string i
  | Float (f, _) ->
      let s = Gdecl_rt.Value_sexp.float_to_string f in
      if f < 0.0 then "(" ^ s ^ ")" else s
  | Str (s, _) -> escape s
  | Bool (b, _) -> string_of_bool b
  | Id (x, _) -> x
  | Self _ -> "self"
  | Field (e, f, _) -> post e ^ "." ^ f
  | Length (e, _) -> "length " ^ post e
  | Not (e, _) -> "(not " ^ post e ^ ")"
  | IsSome (e, _) -> "is_some " ^ post e
  | Bin (o, a, b, _) -> "(" ^ expr_str a ^ " " ^ op_str o ^ " " ^ expr_str b ^ ")"
  | Forall (x, l, b, _) -> "(forall " ^ x ^ " in " ^ expr_str l ^ ". " ^ expr_str b ^ ")"
  | Exists (x, l, b, _) -> "(exists " ^ x ^ " in " ^ expr_str l ^ ". " ^ expr_str b ^ ")"

and post e = match e with Length _ | IsSome _ -> "(" ^ expr_str e ^ ")" | _ -> expr_str e

let fields_str fs =
  "{ " ^ String.concat ", " (List.map (fun f -> f.fname ^ " : " ^ ty_str f.fty) fs) ^ " }"

let variant_str v =
  match v.vpayload with
  | PPos [] -> v.vname
  | PPos ts -> v.vname ^ " " ^ String.concat " " (List.map ty_atom ts)
  | PNamed fs -> v.vname ^ " " ^ fields_str fs

let clause_str = function
  | Invariant (n, e, _) -> "  invariant " ^ n ^ " : " ^ expr_str e
  | Acyclic (f, _) -> "  acyclic " ^ f
  | Unique (f, path, _) -> "  unique " ^ f ^ " within " ^ String.concat "." path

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
      | Node { nname; fields; clauses; _ } ->
          Buffer.add_string b ("\nnode " ^ nname ^ " = " ^ fields_str fields ^ "\n");
          List.iter (fun c -> Buffer.add_string b (clause_str c ^ "\n")) clauses)
    f.decls;
  Buffer.add_string b ("\nroot " ^ fst f.root ^ "\n");
  Buffer.contents b
