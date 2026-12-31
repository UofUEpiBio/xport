type expr =
  | Id of string
  | Str of string
  | Int of int
  | Lit of string
  | Call of expr * arg list
  | Dollar of expr * string
  | Index of expr * expr
  | Fun of (string * expr option) list * expr list
  | If of expr * expr list * expr list
  | Assign of expr * expr
  | Super_assign of expr * expr
  | Binary of string * expr * expr
  | Unary of string * expr
  | Block of expr list
  | Raw of string

and arg =
  { name : string option
  ; value : expr
  }

let reserved =
  [ "if"
  ; "else"
  ; "repeat"
  ; "while"
  ; "function"
  ; "for"
  ; "next"
  ; "break"
  ; "TRUE"
  ; "FALSE"
  ; "NULL"
  ; "Inf"
  ; "NaN"
  ; "NA"
  ; "in"
  ]
;;

let syntactic s =
  s = "..."
  || (s <> ""
      && (not (List.mem s reserved))
      && (match s.[0] with
          | 'a' .. 'z' | 'A' .. 'Z' | '.' -> true
          | _ -> false)
      && String.for_all
           (function
             | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' -> true
             | _ -> false)
           s)
;;

let name s =
  if syntactic s
  then s
  else "`" ^ String.concat "\\`" (String.split_on_char '`' (String.escaped s)) ^ "`"
;;

(* UTF-8 passes through: R reads a backslash followed by digits as octal. *)
let string s =
  let b = Buffer.create (String.length s + 2) in
  let utf_8 = String.is_valid_utf_8 s in
  Buffer.add_char b '"';
  String.iter
    (function
      | ('"' | '\\') as c ->
        Buffer.add_char b '\\';
        Buffer.add_char b c
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when c < ' ' || c = '\127' || (c > '\127' && not utf_8) ->
        Printf.bprintf b "\\x%02x" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b
;;

let arg value = { name = None; value }
let named n value = { name = Some n; value }
let call f args = Call (Id f, List.map arg args)

let flat_only = function
  | Fun _ | If _ | Block _ -> true
  | _ -> false
;;

let rec has_block = function
  | Fun _ | If _ | Block _ -> true
  | Call (f, args) -> has_block f || List.exists (fun a -> has_block a.value) args
  | Dollar (e, _) -> has_block e
  | Index (a, b) | Assign (a, b) | Super_assign (a, b) | Binary (_, a, b) ->
    has_block a || has_block b
  | Unary (_, a) -> has_block a
  | Id _ | Str _ | Int _ | Lit _ | Raw _ -> false
;;

let pad depth = String.make (2 * depth) ' '

let rec flat e =
  match e with
  | Id s -> name s
  | Str s -> string s
  | Int n -> string_of_int n ^ "L"
  | Lit s | Raw s -> s
  | Call (f, args) -> flat f ^ "(" ^ String.concat ", " (List.map flat_arg args) ^ ")"
  | Dollar (e, field) -> flat e ^ "$" ^ name field
  | Index (e, i) -> flat e ^ "[[" ^ flat i ^ "]]"
  | Assign (target, value) -> flat target ^ " <- " ^ flat value
  | Super_assign (target, value) -> flat target ^ " <<- " ^ flat value
  | Binary (op, a, b) -> flat a ^ " " ^ op ^ " " ^ flat b
  | Unary (op, a) -> op ^ flat a
  | Fun _ | If _ | Block _ -> invalid_arg "R.flat"

and flat_arg a =
  match a.name with
  | None -> flat a.value
  | Some n -> name n ^ " = " ^ flat a.value
;;

let rec lines ~width depth e : string list =
  match e with
  | _ when (not (has_block e)) && String.length (flat e) + (2 * depth) <= width -> [ flat e ]
  | Call (f, args) when not (flat_only f) ->
    let head = flat f ^ "(" in
    if args = []
    then [ head ^ ")" ]
    else (
      let rendered =
        List.mapi
          (fun i a ->
             let prefix =
               match a.name with
               | None -> ""
               | Some n -> name n ^ " = "
             in
             let body = lines ~width (depth + 1) a.value in
             let body =
               match body with
               | first :: rest -> (pad 1 ^ prefix ^ first) :: List.map (fun l -> pad 1 ^ l) rest
               | [] -> [ pad 1 ^ prefix ]
             in
             let n = List.length body in
             List.mapi
               (fun j l -> if i < List.length args - 1 && j = n - 1 then l ^ "," else l)
               body)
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
  | Dollar (e, field) ->
    (match lines ~width depth e with
     | [ single ] -> [ single ^ "$" ^ name field ]
     | many -> many @ [ "$" ^ name field ])
  | Assign (target, value) -> assignment ~width depth target "<-" value
  | Super_assign (target, value) -> assignment ~width depth target "<<-" value
  | Binary (op, a, b) ->
    (match lines ~width depth a, lines ~width depth b with
     | [ x ], [ y ] -> [ x ^ " " ^ op ^ " " ^ y ]
     | xs, ys -> xs @ [ op ] @ ys)
  | Fun (formals, body) ->
    let formal (n, default) =
      match default with
      | None -> name n
      | Some d -> name n ^ " = " ^ flat d
    in
    let head = "function(" ^ String.concat ", " (List.map formal formals) ^ ") {" in
    (head
     :: List.concat_map (fun e -> List.map (fun l -> pad 1 ^ l) (lines ~width (depth + 1) e)) body)
    @ [ "}" ]
  | Block body ->
    ("{"
     :: List.concat_map (fun e -> List.map (fun l -> pad 1 ^ l) (lines ~width (depth + 1) e)) body)
    @ [ "}" ]
  | If (cond, yes, no) ->
    let branch exprs =
      List.concat_map (fun e -> List.map (fun l -> pad 1 ^ l) (lines ~width (depth + 1) e)) exprs
    in
    ([ "if (" ^ flat cond ^ ") {" ] @ branch yes)
    @ (if no = [] then [] else "} else {" :: branch no)
    @ [ "}" ]
  | Index (e, i) ->
    (match lines ~width depth e with
     | [ single ] -> [ single ^ "[[" ^ flat i ^ "]]" ]
     | many -> many @ [ "[[" ^ flat i ^ "]]" ])
  | Unary (op, a) ->
    (match lines ~width depth a with
     | first :: rest -> (op ^ first) :: rest
     | [] -> [ op ])
  | Id _ | Str _ | Int _ | Lit _ | Raw _ -> [ flat e ]

and assignment ~width depth target op value =
  match lines ~width depth value with
  | first :: rest -> (flat target ^ " " ^ op ^ " " ^ first) :: rest
  | [] -> [ flat target ^ " " ^ op ]
;;

let print ?(width = 100) e = String.concat "\n" (lines ~width 0 e)
