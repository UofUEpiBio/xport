type expr =
  | Id of string
  | Str of string
  | Sym of string
  | Int of int
  | Lit of string
  | Call of expr * arg list
  | Dot of expr * string
  | Index of expr * expr
  | Tuple of expr list
  | Vector of expr list
  | Lambda of string list * expr list
  | Function of string * string list * expr list
  | If of expr * expr list * expr list
  | Assign of expr * expr
  | Binary of string * expr * expr
  | Unary of string * expr
  | Block of expr list
  | Struct of struct_def
  | Module of string * expr list
  | Raw of string

and arg =
  { name : string option
  ; value : expr
  }

and struct_def =
  { is_mutable : bool
  ; name : string
  ; super : string option
  ; fields : (string * string option) list
  ; members : expr list
  }

let reserved =
  [ "baremodule"
  ; "begin"
  ; "break"
  ; "catch"
  ; "const"
  ; "continue"
  ; "do"
  ; "else"
  ; "elseif"
  ; "end"
  ; "export"
  ; "false"
  ; "finally"
  ; "for"
  ; "function"
  ; "global"
  ; "if"
  ; "import"
  ; "let"
  ; "local"
  ; "macro"
  ; "module"
  ; "quote"
  ; "return"
  ; "struct"
  ; "true"
  ; "try"
  ; "using"
  ; "while"
  ; "abstract"
  ; "mutable"
  ; "primitive"
  ; "type"
  ; "in"
  ; "isa"
  ; "where"
  ]
;;

let identifier_start = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> true
  | c -> Char.code c >= 128
;;

let identifier_part = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '!' -> true
  | c -> Char.code c >= 128
;;

let syntactic s =
  s <> ""
  && (not (List.mem s reserved))
  && identifier_start s.[0]
  && String.for_all identifier_part s
;;

let escaped_text ~quote s =
  let b = Buffer.create (String.length s + 2) in
  String.iter
    (function
      | '"' -> Buffer.add_string b (if quote then "\\\"" else "\"")
      | '\\' -> Buffer.add_string b "\\\\"
      | '$' -> Buffer.add_string b "\\$"
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | c when Char.code c < 32 || Char.code c = 127 ->
        Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b
;;

let string s = "\"" ^ escaped_text ~quote:true s ^ "\""
let name s = if syntactic s then s else "var" ^ string s
let qualified s = String.concat "." (List.map name (String.split_on_char '.' s))
let symbol s = Call (Id "Symbol", [ { name = None; value = Str s } ])
let arg value = { name = None; value }
let named n value = { name = Some n; value }
let call f args = Call (Id f, List.map arg args)

let rec has_block = function
  | Lambda (_, ([ _ ] as body)) -> List.exists has_block body
  | Lambda _ | Function _ | If _ | Block _ | Struct _ | Module _ -> true
  | Call (f, args) -> has_block f || List.exists (fun a -> has_block a.value) args
  | Dot (e, _) | Unary (_, e) -> has_block e
  | Index (a, b) | Assign (a, b) | Binary (_, a, b) -> has_block a || has_block b
  | Tuple es | Vector es -> List.exists has_block es
  | Id _ | Str _ | Sym _ | Int _ | Lit _ | Raw _ -> false
;;

let pad depth = String.make (4 * depth) ' '

let parameters params =
  let keyword p = String.length p > 0 && p.[0] = ';' in
  let rendered =
    List.mapi
      (fun i p ->
         if keyword p
         then "; " ^ String.trim (String.sub p 1 (String.length p - 1))
         else if i = 0
         then p
         else ", " ^ p)
      params
  in
  String.concat "" rendered
;;

let rec flat e =
  match e with
  | Id s -> name s
  | Str s -> string s
  | Sym s -> if syntactic s then ":" ^ s else "Symbol(" ^ string s ^ ")"
  | Int n -> string_of_int n
  | Lit s | Raw s -> s
  | Call (f, args) -> flat_callee f ^ "(" ^ String.concat ", " (List.map flat_arg args) ^ ")"
  | Dot (e, field) -> flat_callee e ^ "." ^ name field
  | Index (e, i) -> flat_callee e ^ "[" ^ flat i ^ "]"
  | Tuple [ x ] -> "(" ^ flat x ^ ",)"
  | Tuple xs -> "(" ^ String.concat ", " (List.map flat xs) ^ ")"
  | Vector xs -> "[" ^ String.concat ", " (List.map flat xs) ^ "]"
  | Assign (target, value) -> flat target ^ " = " ^ flat value
  | Binary (op, a, b) -> flat_operand a ^ " " ^ op ^ " " ^ flat_operand b
  | Unary (op, a) -> op ^ flat_operand a
  | Lambda (params, [ body ]) -> "(" ^ parameters params ^ ") -> " ^ flat body
  | Lambda _ | Function _ | If _ | Block _ | Struct _ | Module _ -> invalid_arg "Julia.flat"

and flat_callee e =
  match e with
  | Lambda _ | Binary _ | Unary _ | Assign _ -> "(" ^ flat e ^ ")"
  | _ -> flat e

and flat_operand e =
  match e with
  | Binary _ | Lambda _ | Assign _ -> "(" ^ flat e ^ ")"
  | _ -> flat e

and flat_arg a =
  match a.name with
  | None -> flat a.value
  | Some n -> name n ^ " = " ^ flat a.value
;;

let indent depth lines = List.map (fun l -> pad depth ^ l) lines

let suffixed lines suffix =
  match List.rev lines with
  | last :: rest -> List.rev ((last ^ suffix) :: rest)
  | [] -> [ suffix ]
;;

let rec lines ~width depth e : string list =
  match e with
  | _ when (not (has_block e)) && String.length (flat e) + (4 * depth) <= width -> [ flat e ]
  | Call (f, args) when not (has_block f) ->
    let head = flat_callee f ^ "(" in
    if args = []
    then [ head ^ ")" ]
    else (
      let last = List.length args - 1 in
      let rendered =
        List.mapi
          (fun i a ->
             let prefix =
               match a.name with
               | None -> ""
               | Some n -> name n ^ " = "
             in
             let body =
               match lines ~width (depth + 1) a.value with
               | first :: rest -> (prefix ^ first) :: rest
               | [] -> [ prefix ]
             in
             let n = List.length body in
             indent 1 (List.mapi (fun j l -> if i < last && j = n - 1 then l ^ "," else l) body))
          args
      in
      (head :: List.concat rendered) @ [ ")" ])
  | Call (f, args) ->
    let callee = lines ~width depth f in
    let last = List.length callee - 1 in
    List.mapi
      (fun i l ->
         let l = if i = 0 then "(" ^ l else l in
         if i = last then l ^ ")(" ^ String.concat ", " (List.map flat_arg args) ^ ")" else l)
      callee
  | Dot (e, field) -> suffixed (lines ~width depth e) ("." ^ name field)
  | Index (e, i) -> suffixed (lines ~width depth e) ("[" ^ flat i ^ "]")
  | Tuple xs -> collection ~width depth "(" (if List.length xs = 1 then ",)" else ")") xs
  | Vector xs -> collection ~width depth "[" "]" xs
  | Assign (target, value) ->
    (match lines ~width depth value with
     | first :: rest -> (flat target ^ " = " ^ first) :: rest
     | [] -> [ flat target ^ " =" ])
  | Binary (op, a, b) -> suffixed (lines ~width depth a) (" " ^ op) @ lines ~width depth b
  | Unary (op, a) ->
    (match lines ~width depth a with
     | first :: rest -> (op ^ first) :: rest
     | [] -> [ op ])
  | Lambda (params, body) ->
    (("function (" ^ parameters params ^ ")") :: body_lines ~width depth body) @ [ "end" ]
  | Function (fname, params, body) ->
    (("function " ^ qualified fname ^ "(" ^ parameters params ^ ")") :: body_lines ~width depth body)
    @ [ "end" ]
  | Block body -> ("begin" :: body_lines ~width depth body) @ [ "end" ]
  | If (cond, yes, no) -> conditional ~width depth cond yes no "if"
  | Struct s ->
    let header =
      (if s.is_mutable then "mutable struct " else "struct ")
      ^ name s.name
      ^
      match s.super with
      | Some super -> " <: " ^ super
      | None -> ""
    in
    let fields =
      List.map
        (fun (field, ty) ->
           match ty with
           | Some ty -> name field ^ "::" ^ ty
           | None -> name field)
        s.fields
    in
    let members = List.concat_map (lines ~width (depth + 1)) s.members in
    (header :: indent 1 fields) @ indent 1 members @ [ "end" ]
  | Module (mname, body) ->
    (("module " ^ name mname) :: List.concat_map (fun e -> "" :: lines ~width depth e) body)
    @ [ ""; "end" ]
  | Id _ | Str _ | Sym _ | Int _ | Lit _ | Raw _ -> [ flat e ]

and body_lines ~width depth body =
  indent 1 (List.concat_map (fun e -> lines ~width (depth + 1) e) body)

and conditional ~width depth cond yes no keyword =
  let head = keyword ^ " " ^ flat cond in
  let tail =
    match no with
    | [] -> [ "end" ]
    | [ If (c, y, n) ] -> conditional ~width depth c y n "elseif"
    | no -> ("else" :: body_lines ~width depth no) @ [ "end" ]
  in
  (head :: body_lines ~width depth yes) @ tail

and collection ~width depth opening closing xs =
  let last = List.length xs - 1 in
  let rendered =
    List.mapi
      (fun i e ->
         let body = lines ~width (depth + 1) e in
         let n = List.length body in
         indent 1 (List.mapi (fun j l -> if i < last && j = n - 1 then l ^ "," else l) body))
      xs
  in
  (opening :: List.concat rendered) @ [ closing ]
;;

let print ?(width = 100) e = String.concat "\n" (lines ~width 0 e)
