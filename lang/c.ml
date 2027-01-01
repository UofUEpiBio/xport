type expr = string

type stmt =
  | Raw of string
  | Decl of
      { ty : string
      ; name : string
      ; init : expr option
      }
  | Assign of expr * expr
  | Eval of expr
  | Return of expr option
  | If of expr * stmt list * stmt list
  | For of
      { init : stmt
      ; cond : expr
      ; step : expr
      ; body : stmt list
      }
  | Switch of expr * case list * stmt list
  | Block of stmt list
  | Macro of
      { name : string
      ; args : expr list
      ; body : stmt list
      }

and case =
  { label : expr
  ; body : stmt list
  }

type param =
  { ty : string
  ; name : string
  }

type func =
  { attrs : string list
  ; ret : string
  ; name : string
  ; params : param list
  ; body : stmt list
  }

type item =
  | Func of func
  | Table of
      { decl : string
      ; entries : expr list
      }
  | Text of string

let string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | c when Char.code c < 32 || Char.code c = 127 ->
        Buffer.add_string b (Printf.sprintf "\\%03o" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b
;;

let identifier s =
  String.map
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> c
      | _ -> '_')
    s
;;

let call f args = f ^ "(" ^ String.concat ", " args ^ ")"
let int n = string_of_int n
let int_literal n = if n < 0 then Printf.sprintf "(%dLL)" n else Printf.sprintf "%dLL" n
let decl ?init ty name = Decl { ty; name; init }

let rec print_stmt b depth stmt =
  let pad = String.make depth '\t' in
  let line text = Buffer.add_string b (pad ^ text ^ "\n") in
  let body stmts = List.iter (print_stmt b (depth + 1)) stmts in
  match stmt with
  | Raw text -> List.iter line (String.split_on_char '\n' text)
  | Decl { ty; name; init = None } -> line (Printf.sprintf "%s %s;" ty name)
  | Decl { ty; name; init = Some e } -> line (Printf.sprintf "%s %s = %s;" ty name e)
  | Assign (target, value) -> line (Printf.sprintf "%s = %s;" target value)
  | Eval e -> line (e ^ ";")
  | Return None -> line "return;"
  | Return (Some e) -> line (Printf.sprintf "return %s;" e)
  | If (cond, yes, no) ->
    line (Printf.sprintf "if (%s) {" cond);
    body yes;
    if no = []
    then line "}"
    else (
      line "} else {";
      body no;
      line "}")
  | For { init; cond; step; body = stmts } ->
    let header =
      let b' = Buffer.create 32 in
      print_stmt b' 0 init;
      String.trim (Buffer.contents b')
    in
    line (Printf.sprintf "for (%s %s; %s) {" header cond step);
    body stmts;
    line "}"
  | Switch (scrutinee, cases, default) ->
    line (Printf.sprintf "switch (%s) {" scrutinee);
    List.iter
      (fun { label; body = stmts } ->
         line (Printf.sprintf "case %s: {" label);
         List.iter (print_stmt b (depth + 2)) stmts;
         line "}")
      cases;
    if default <> []
    then (
      line "default: {";
      List.iter (print_stmt b (depth + 2)) default;
      line "}");
    line "}"
  | Macro { name; args; body = stmts } ->
    line (Printf.sprintf "%s(%s, {" name (String.concat ", " args));
    body stmts;
    line "});"
  | Block stmts ->
    line "{";
    body stmts;
    line "}"
;;

let print_stmts ?(depth = 1) stmts =
  let b = Buffer.create 256 in
  List.iter (print_stmt b depth) stmts;
  Buffer.contents b
;;

let print_func f =
  let params =
    match f.params with
    | [] -> "void"
    | ps -> String.concat ", " (List.map (fun (p : param) -> p.ty ^ " " ^ p.name) ps)
  in
  let attrs = String.concat "" (List.map (fun a -> a ^ " ") f.attrs) in
  Printf.sprintf "%s%s\n%s(%s)\n{\n%s}\n" attrs f.ret f.name params (print_stmts f.body)
;;

let print items =
  String.concat
    "\n"
    (List.map
       (function
         | Func f -> print_func f
         | Table { decl; entries } ->
           Printf.sprintf
             "%s = {\n%s};\n"
             decl
             (String.concat "" (List.map (fun e -> "\t" ^ e ^ ",\n") entries))
         | Text text -> text)
       items)
;;
