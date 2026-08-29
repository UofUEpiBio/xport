type tok =
  | UIDENT of string
  | LIDENT of string
  | INT of int64
  | FLOAT of float
  | STRING of string
  | KW of string
  | SYM of string
  | FIELDDOT (* a '.' glued to what precedes and follows: field access *)
  | EOF

let keywords =
  [
    "schema";
    "import";
    "data";
    "node";
    "root";
    "invariant";
    "acyclic";
    "unique";
    "within";
    "forall";
    "exists";
    "in";
    "not";
    "true";
    "false";
    "self";
    "length";
    "is_some";
  ]

let tokenize (s : string) : (tok * Loc.t) array =
  let n = String.length s in
  let toks = ref [] in
  let line = ref 1 and bol = ref 0 in
  let i = ref 0 in
  let loc_at p = { Loc.line = !line; col = p - !bol + 1 } in
  let push t l = toks := (t, l) :: !toks in
  let is_ident_start c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' in
  let is_digit c = c >= '0' && c <= '9' in
  let is_ident c = is_ident_start c || is_digit c || c = '\'' in
  while !i < n do
    let c = s.[!i] in
    let l = loc_at !i in
    if c = '\n' then (
      incr i;
      incr line;
      bol := !i)
    else if c = ' ' || c = '\t' || c = '\r' then incr i
    else if c = '-' && !i + 1 < n && s.[!i + 1] = '-' then
      while !i < n && s.[!i] <> '\n' do
        incr i
      done
    else if is_ident_start c then begin
      let st = !i in
      while !i < n && is_ident s.[!i] do
        incr i
      done;
      let w = String.sub s st (!i - st) in
      if List.mem w keywords then push (KW w) l
      else if w.[0] >= 'A' && w.[0] <= 'Z' then push (UIDENT w) l
      else push (LIDENT w) l
    end
    else if is_digit c then begin
      let st = !i in
      if c = '0' && !i + 1 < n && (s.[!i + 1] = 'x' || s.[!i + 1] = 'X') then begin
        i := !i + 2;
        while
          !i < n
          && (is_digit s.[!i]
             || (s.[!i] >= 'a' && s.[!i] <= 'f')
             || (s.[!i] >= 'A' && s.[!i] <= 'F'))
        do
          incr i
        done
      end
      else begin
        while !i < n && is_digit s.[!i] do
          incr i
        done;
        let is_float = ref false in
        if !i + 1 < n && s.[!i] = '.' && is_digit s.[!i + 1] then (
          is_float := true;
          incr i;
          while !i < n && is_digit s.[!i] do
            incr i
          done);
        (if !i < n && (s.[!i] = 'e' || s.[!i] = 'E') then
           let j =
             if !i + 1 < n && (s.[!i + 1] = '+' || s.[!i + 1] = '-') then !i + 2 else !i + 1
           in
           if j < n && is_digit s.[j] then (
             is_float := true;
             i := j;
             while !i < n && is_digit s.[!i] do
               incr i
             done));
        if !is_float then ()
      end;
      let text = String.sub s st (!i - st) in
      let is_float =
        String.exists
          (fun c ->
            c = '.' || ((c = 'e' || c = 'E') && not (String.length text > 1 && text.[1] = 'x')))
          text
      in
      if is_float then push (FLOAT (float_of_string text)) l
      else
        match Int64.of_string_opt text with
        | Some v -> push (INT v) l
        | None -> Loc.error l "integer literal %s is out of range" text
    end
    else if c = '"' then begin
      incr i;
      let b = Buffer.create 16 in
      let closed = ref false in
      while not !closed do
        if !i >= n || s.[!i] = '\n' then Loc.error l "unterminated string literal";
        let c = s.[!i] in
        incr i;
        if c = '"' then closed := true
        else if c = '\\' then begin
          if !i >= n then Loc.error l "unterminated string literal";
          let e = s.[!i] in
          incr i;
          match e with
          | '\\' -> Buffer.add_char b '\\'
          | '"' -> Buffer.add_char b '"'
          | 'n' -> Buffer.add_char b '\n'
          | 't' -> Buffer.add_char b '\t'
          | 'r' -> Buffer.add_char b '\r'
          | 'x' when !i + 1 < n -> (
              match int_of_string_opt ("0x" ^ String.sub s !i 2) with
              | Some v ->
                  i := !i + 2;
                  Buffer.add_char b (Char.chr v)
              | None -> Loc.error l "bad \\x escape in string literal")
          | _ -> Loc.error l "unknown escape \\%c in string literal" e
        end
        else Buffer.add_char b c
      done;
      push (STRING (Buffer.contents b)) l
    end
    else begin
      let two = if !i + 1 < n then String.sub s !i 2 else "" in
      if List.mem two [ "=="; "!="; "<="; ">="; "&&"; "||" ] then (
        push (SYM two) l;
        i := !i + 2)
      else if c = '.' then begin
        let glued_before = !i > 0 && (is_ident s.[!i - 1] || s.[!i - 1] = ')') in
        let glued_after = !i + 1 < n && is_ident_start s.[!i + 1] in
        push (if glued_before && glued_after then FIELDDOT else SYM ".") l;
        incr i
      end
      else if String.contains "{}(),:=|+-*<>" c then (
        push (SYM (String.make 1 c)) l;
        incr i)
      else Loc.error l "unexpected character %C" c
    end
  done;
  push EOF (loc_at n);
  Array.of_list (List.rev !toks)
