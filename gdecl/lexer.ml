type tok =
  | UIDENT of string
  | LIDENT of string
  | KW of string
  | SYM of string
  | EOF

let keywords = [ "schema"; "import"; "data"; "node"; "root"; "acyclic" ]

let tokenize (s : string) : (tok * Loc.t) array =
  let n = String.length s in
  let toks = ref [] in
  let line = ref 1
  and bol = ref 0 in
  let i = ref 0 in
  let loc_at p = { Loc.line = !line; col = p - !bol + 1 } in
  let push t l = toks := (t, l) :: !toks in
  let is_ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' in
  let is_ident c = is_ident_start c || (c >= '0' && c <= '9') || c = '\'' in
  while !i < n do
    let c = s.[!i] in
    let l = loc_at !i in
    if c = '\n'
    then (
      incr i;
      incr line;
      bol := !i)
    else if c = ' ' || c = '\t' || c = '\r'
    then incr i
    else if c = '-' && !i + 1 < n && s.[!i + 1] = '-'
    then
      while !i < n && s.[!i] <> '\n' do
        incr i
      done
    else if is_ident_start c
    then (
      let st = !i in
      while !i < n && is_ident s.[!i] do
        incr i
      done;
      let w = String.sub s st (!i - st) in
      if List.mem w keywords
      then push (KW w) l
      else if w.[0] >= 'A' && w.[0] <= 'Z'
      then push (UIDENT w) l
      else push (LIDENT w) l)
    else if String.contains "{}(),:=|" c
    then (
      push (SYM (String.make 1 c)) l;
      incr i)
    else Loc.error l "unexpected character %C" c
  done;
  push EOF (loc_at n);
  Array.of_list (List.rev !toks)
;;
