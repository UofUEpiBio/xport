open Ast
open Lexer

type st = { toks : (tok * Loc.t) array; mutable p : int }

let peek st = fst st.toks.(st.p)
let loc st = snd st.toks.(st.p)
let advance st = if st.p < Array.length st.toks - 1 then st.p <- st.p + 1

let describe = function
  | UIDENT s | LIDENT s -> Printf.sprintf "`%s`" s
  | INT i -> Printf.sprintf "`%Ld`" i
  | FLOAT f -> Printf.sprintf "`%s`" (Gdecl_rt.Value_sexp.float_to_string f)
  | STRING _ -> "a string literal"
  | KW s | SYM s -> Printf.sprintf "`%s`" s
  | FIELDDOT -> "`.`"
  | EOF -> "end of input"

let fail st fmt = Printf.ksprintf (fun m -> raise (Loc.Error (loc st, m))) fmt

let expect_sym st s what =
  if peek st = SYM s then advance st
  else fail st "expected `%s` %s, found %s" s what (describe (peek st))

let expect_kw st k what =
  if peek st = KW k then advance st
  else fail st "expected `%s` %s, found %s" k what (describe (peek st))

let uident st what =
  match peek st with
  | UIDENT s ->
      advance st;
      s
  | t -> fail st "expected a capitalised name %s, found %s" what (describe t)

let lident st what =
  match peek st with
  | LIDENT s ->
      advance st;
      s
  | t -> fail st "expected a lowercase name %s, found %s" what (describe t)

(* ---- types ---- *)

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

and starts_atom st = match peek st with UIDENT _ | LIDENT _ | SYM "(" -> true | _ -> false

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
      if peek st = SYM "," then begin
        let items = ref [ first ] in
        while peek st = SYM "," do
          advance st;
          items := ty st :: !items
        done;
        expect_sym st ")" "to close the tuple type";
        TTuple (List.rev !items, l)
      end
      else (
        expect_sym st ")" "to close the parenthesised type";
        first)
  | t -> fail st "expected a type, found %s" (describe t)

(* ---- expressions ---- *)

let rec expr st : expr = or_expr st

and or_expr st =
  let l = ref (and_expr st) in
  while peek st = SYM "||" do
    let lc = loc st in
    advance st;
    l := Bin (Or, !l, and_expr st, lc)
  done;
  !l

and and_expr st =
  let l = ref (not_expr st) in
  while peek st = SYM "&&" do
    let lc = loc st in
    advance st;
    l := Bin (And, !l, not_expr st, lc)
  done;
  !l

and not_expr st =
  match peek st with
  | KW "not" ->
      let l = loc st in
      advance st;
      Not (not_expr st, l)
  | _ -> cmp_expr st

and cmp_expr st =
  let a = add_expr st in
  let op =
    match peek st with
    | SYM "==" -> Some Eq
    | SYM "!=" -> Some Ne
    | SYM "<" -> Some Lt
    | SYM "<=" -> Some Le
    | SYM ">" -> Some Gt
    | SYM ">=" -> Some Ge
    | _ -> None
  in
  match op with
  | None -> a
  | Some o ->
      let l = loc st in
      advance st;
      let b = add_expr st in
      (match peek st with
      | SYM ("==" | "!=" | "<" | "<=" | ">" | ">=") ->
          fail st "comparisons do not chain; parenthesise one side"
      | _ -> ());
      Bin (o, a, b, l)

and add_expr st =
  let l = ref (mul_expr st) in
  let continue = ref true in
  while !continue do
    match peek st with
    | SYM (("+" | "-") as s) ->
        let lc = loc st in
        advance st;
        l := Bin ((if s = "+" then Add else Sub), !l, mul_expr st, lc)
    | _ -> continue := false
  done;
  !l

and mul_expr st =
  let l = ref (unary st) in
  while peek st = SYM "*" do
    let lc = loc st in
    advance st;
    l := Bin (Mul, !l, unary st, lc)
  done;
  !l

and unary st =
  let l = loc st in
  match peek st with
  | KW "length" ->
      advance st;
      Length (postfix st, l)
  | KW "is_some" ->
      advance st;
      IsSome (postfix st, l)
  | SYM "-" -> (
      advance st;
      match peek st with
      | INT i ->
          advance st;
          Int (Int64.neg i, l)
      | FLOAT f ->
          advance st;
          Float (Float.neg f, l)
      | t -> fail st "`-` is only allowed before a number literal, found %s" (describe t))
  | _ -> postfix st

and postfix st =
  let e = ref (atom st) in
  while peek st = FIELDDOT do
    let l = loc st in
    advance st;
    let f = lident st "after `.`" in
    e := Field (!e, f, l)
  done;
  !e

and atom st : expr =
  let l = loc st in
  match peek st with
  | INT i ->
      advance st;
      Int (i, l)
  | FLOAT f ->
      advance st;
      Float (f, l)
  | STRING s ->
      advance st;
      Str (s, l)
  | KW "true" ->
      advance st;
      Bool (true, l)
  | KW "false" ->
      advance st;
      Bool (false, l)
  | KW "self" ->
      advance st;
      Self l
  | LIDENT x ->
      advance st;
      Id (x, l)
  | SYM "(" ->
      advance st;
      let e = expr st in
      expect_sym st ")" "to close the parenthesised expression";
      e
  | KW (("forall" | "exists") as q) ->
      advance st;
      let x = lident st "as the bound variable" in
      expect_kw st "in" "after the bound variable";
      let lst = or_expr st in
      expect_sym st "." "after the list (a `.` followed by a space ends the binder)";
      let body = expr st in
      if q = "forall" then Forall (x, lst, body, l) else Exists (x, lst, body, l)
  | t -> fail st "expected an expression, found %s" (describe t)

(* ---- declarations ---- *)

let record st : field list =
  expect_sym st "{" "to open the record";
  let fields = ref [] in
  let continue = ref true in
  while !continue do
    if peek st = SYM "}" then continue := false
    else begin
      let floc = loc st in
      let fname = lident st "as a field name" in
      expect_sym st ":" "after the field name";
      let fty = ty st in
      fields := { fname; fty; floc } :: !fields;
      if peek st = SYM "," then advance st else continue := false
    end
  done;
  expect_sym st "}" "to close the record";
  List.rev !fields

let variants st : variant list =
  if peek st = SYM "|" then advance st;
  let one () =
    let vloc = loc st in
    let vname = uident st "as a constructor name" in
    let vpayload =
      if peek st = SYM "{" then PNamed (record st)
      else begin
        let ts = ref [] in
        while starts_atom st do
          ts := ty_atom st :: !ts
        done;
        PPos (List.rev !ts)
      end
    in
    { vname; vpayload; vloc }
  in
  let vs = ref [ one () ] in
  while peek st = SYM "|" do
    advance st;
    vs := one () :: !vs
  done;
  List.rev !vs

let clause st : clause option =
  let l = loc st in
  match peek st with
  | KW "invariant" ->
      advance st;
      let n = lident st "as the invariant's name" in
      expect_sym st ":" "after the invariant name";
      Some (Invariant (n, expr st, l))
  | KW "acyclic" ->
      advance st;
      Some (Acyclic (lident st "after `acyclic`", l))
  | KW "unique" ->
      advance st;
      let f = lident st "after `unique`" in
      expect_kw st "within" "after the field name";
      let first = uident st "as the start of the path (the root node)" in
      let path = ref [ first ] in
      while peek st = FIELDDOT do
        advance st;
        path := lident st "in the path" :: !path
      done;
      Some (Unique (f, List.rev !path, l))
  | _ -> None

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
        while match peek st with LIDENT _ -> true | _ -> false do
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
        let clauses = ref [] in
        let more = ref true in
        while !more do
          match clause st with Some c -> clauses := c :: !clauses | None -> more := false
        done;
        decls := Node { nname; fields; clauses = List.rev !clauses; nloc = l } :: !decls
    | KW "root" -> continue := false
    | t -> fail st "expected `data`, `node` or `root`, found %s" (describe t)
  done;
  let rl = loc st in
  expect_kw st "root" "";
  let rn = uident st "as the root node's name" in
  if peek st <> EOF then fail st "unexpected %s after the root declaration" (describe (peek st));
  { sname; imports = List.rev !imports; decls = List.rev !decls; root = (rn, rl) }
