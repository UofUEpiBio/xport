open Ast
open Lexer

type st =
  { toks : (tok * Loc.t) array
  ; mutable p : int
  }

let peek st = fst st.toks.(st.p)
let loc st = snd st.toks.(st.p)
let advance st = if st.p < Array.length st.toks - 1 then st.p <- st.p + 1

let describe = function
  | UIDENT s | LIDENT s | KW s | SYM s -> Printf.sprintf "`%s`" s
  | EOF -> "end of input"
;;

let fail st fmt = Printf.ksprintf (fun m -> raise (Loc.Error (loc st, m))) fmt

let expect_sym st s what =
  if peek st = SYM s
  then advance st
  else fail st "expected `%s` %s, found %s" s what (describe (peek st))
;;

let expect_kw st k what =
  if peek st = KW k
  then advance st
  else fail st "expected `%s` %s, found %s" k what (describe (peek st))
;;

let uident st what =
  match peek st with
  | UIDENT s ->
    advance st;
    s
  | t -> fail st "expected a capitalised name %s, found %s" what (describe t)
;;

let lident st what =
  match peek st with
  | LIDENT s ->
    advance st;
    s
  | t -> fail st "expected a lowercase name %s, found %s" what (describe t)
;;

let starts_atom st =
  match peek st with
  | UIDENT _ | LIDENT _ | SYM "(" -> true
  | _ -> false
;;

let rec ty st : ty =
  match peek st with
  | UIDENT n ->
    let l = loc st in
    advance st;
    let args = ref [] in
    while starts_atom st do
      args := ty_atom st :: !args
    done;
    TApp (n, List.rev !args, l)
  | _ -> ty_atom st

and ty_atom st : ty =
  let l = loc st in
  match peek st with
  | UIDENT n ->
    advance st;
    TApp (n, [], l)
  | LIDENT v ->
    advance st;
    TVar (v, l)
  | SYM "(" ->
    advance st;
    let first = ty st in
    if peek st = SYM ","
    then (
      let items = ref [ first ] in
      while peek st = SYM "," do
        advance st;
        items := ty st :: !items
      done;
      expect_sym st ")" "to close the tuple type";
      TTuple (List.rev !items, l))
    else (
      expect_sym st ")" "to close the parenthesised type";
      first)
  | t -> fail st "expected a type, found %s" (describe t)
;;

let record st : field list =
  expect_sym st "{" "to open the record";
  let fields = ref [] in
  let continue = ref true in
  while !continue do
    if peek st = SYM "}"
    then continue := false
    else (
      let floc = loc st in
      let fname = lident st "as a field name" in
      expect_sym st ":" "after the field name";
      let fty = ty st in
      fields := { fname; fty; floc } :: !fields;
      if peek st = SYM "," then advance st else continue := false)
  done;
  expect_sym st "}" "to close the record";
  List.rev !fields
;;

let variants st : variant list =
  if peek st = SYM "|" then advance st;
  let one () =
    let vloc = loc st in
    let vname = uident st "as a constructor name" in
    let vpayload =
      if peek st = SYM "{"
      then PNamed (record st)
      else (
        let ts = ref [] in
        while starts_atom st do
          ts := ty_atom st :: !ts
        done;
        PPos (List.rev !ts))
    in
    { vname; vpayload; vloc }
  in
  let vs = ref [ one () ] in
  while peek st = SYM "|" do
    advance st;
    vs := one () :: !vs
  done;
  List.rev !vs
;;

let file_of_string (src : string) : file =
  let st = { toks = tokenize src; p = 0 } in
  expect_kw st "schema" "at the start of the file";
  let sname = uident st "as the schema name" in
  let imports = ref [] in
  while peek st = KW "import" do
    advance st;
    let l = loc st in
    imports := (uident st "after `import`", l) :: !imports
  done;
  let decls = ref [] in
  let continue = ref true in
  while !continue do
    let l = loc st in
    match peek st with
    | KW "data" ->
      advance st;
      let dname = uident st "as the type name" in
      let params = ref [] in
      while
        match peek st with
        | LIDENT _ -> true
        | _ -> false
      do
        params := lident st "" :: !params
      done;
      expect_sym st "=" "after the type name";
      let body = if peek st = SYM "{" then Record (record st) else Sum (variants st) in
      decls := Data { dname; params = List.rev !params; body; dloc = l } :: !decls
    | KW "node" ->
      advance st;
      let nname = uident st "as the node name" in
      expect_sym st "=" "after the node name";
      let fields = record st in
      let acyclic = ref [] in
      while peek st = KW "acyclic" do
        advance st;
        let al = loc st in
        acyclic := (lident st "after `acyclic`", al) :: !acyclic
      done;
      decls := Node { nname; fields; acyclic = List.rev !acyclic; nloc = l } :: !decls
    | KW "root" -> continue := false
    | t -> fail st "expected `data`, `node` or `root`, found %s" (describe t)
  done;
  let rl = loc st in
  expect_kw st "root" "";
  let rn = uident st "as the root node's name" in
  if peek st <> EOF then fail st "unexpected %s after the root declaration" (describe (peek st));
  { sname; imports = List.rev !imports; decls = List.rev !decls; root = rn, rl }
;;
