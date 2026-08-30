(* parse (print a) = a for random ASTs (locations ignored). *)
open Base_quickcheck
open Gdecl
module G = Generator
open G.Let_syntax

let l = Loc.none
let upper = G.of_list [ "A"; "B"; "Foo"; "Pair" ]
let lower = G.of_list [ "x"; "y"; "name"; "xs" ]

let rec ty d : Ast.ty G.t =
  let leaf =
    G.union
      [
        (let%map n = G.of_list [ "Int"; "Float"; "Bool"; "String"; "Bytes"; "A"; "Foo" ] in
         Ast.TApp (n, [], l));
        (let%map v = lower in
         Ast.TVar (v, l));
      ]
  in
  if d = 0 then leaf
  else
    let sub = ty (d - 1) in
    G.union
      [
        leaf;
        (let%map t = sub in
         Ast.TApp ("List", [ t ], l));
        (let%map t = sub in
         Ast.TApp ("Option", [ t ], l));
        (let%map t = upper and u = sub in
         Ast.TApp ("Ref", [ Ast.TApp (t, [], l) ], l) |> fun r ->
         ignore u;
         r);
        (let%map n = upper and a = sub and b = sub in
         Ast.TApp (n, [ a; b ], l));
        (let%map a = sub and b = sub in
         Ast.TTuple ([ a; b ], l));
      ]

let name_chars = G.of_list [ "a"; "b"; " "; "\""; "\\"; "\n"; "\t"; "\x01"; "é" ]

let rec expr d : Ast.expr G.t =
  let base =
    G.union
      [
        (let%map i = G.int64_uniform_inclusive (-1000L) 1000L in
         Ast.Int (i, l));
        (let%map f = G.of_list [ 1.5; -0.25; 1e10; 3.0; 0.1 ] in
         Ast.Float (f, l));
        (let%map s = G.list name_chars in
         Ast.Str (String.concat "" s, l));
        (let%map b = G.bool in
         Ast.Bool (b, l));
        (let%map x = lower in
         Ast.Id (x, l));
        G.return (Ast.Self l);
      ]
  in
  let path d : Ast.expr G.t =
    let rec go d =
      let root =
        G.union
          [
            (let%map x = lower in
             Ast.Id (x, l));
            G.return (Ast.Self l);
          ]
      in
      if d = 0 then root
      else
        let%bind e = go (d - 1) and f = lower in
        G.return (Ast.Field (e, f, l))
    in
    go d
  in
  if d = 0 then base
  else
    let sub = expr (d - 1) in
    G.union
      [
        base;
        path 2;
        (let%map e = sub in
         Ast.Length (e, l));
        (let%map e = sub in
         Ast.Not (e, l));
        (let%map e = sub in
         Ast.IsSome (e, l));
        (let%map op = G.of_list Ast.[ Add; Sub; Mul; Eq; Ne; Lt; Le; Gt; Ge; And; Or ]
         and a = sub
         and b = sub in
         Ast.Bin (op, a, b, l));
        (let%map x = lower and e = sub and b = sub in
         Ast.Forall (x, e, b, l));
        (let%map x = lower and e = sub and b = sub in
         Ast.Exists (x, e, b, l));
      ]

let fields : Ast.field list G.t =
  G.list_with_length ~length:2
    (let%map n = lower and t = ty 2 in
     { Ast.fname = n; fty = t; floc = l })
  |> G.bind ~f:(fun l -> G.return l)

let decl : Ast.decl G.t =
  G.union
    [
      (let%map n = upper and ps = G.list_with_length ~length:1 lower and fs = fields in
       Ast.Data { dname = n; params = ps; body = Record fs; dloc = l });
      (let%map n = upper
       and vs =
         G.list_with_length ~length:2
           (let%bind vn = upper in
            G.union
              [
                (let%map ts = G.list_with_length ~length:2 (ty 1) in
                 { Ast.vname = vn; vpayload = PPos ts; vloc = l });
                (let%map fs = fields in
                 { Ast.vname = vn; vpayload = PNamed fs; vloc = l });
                G.return { Ast.vname = vn; vpayload = PPos []; vloc = l };
              ])
       in
       Ast.Data { dname = n; params = []; body = Sum vs; dloc = l });
      (let%map n = upper
       and fs = fields
       and cs =
         G.list_with_length ~length:2
           (G.union
              [
                (let%map n = lower and e = expr 3 in
                 Ast.Invariant (n, e, l));
                (let%map f = lower in
                 Ast.Acyclic (f, l));
                (let%map f = lower and r = upper and rf = lower in
                 Ast.Unique (f, [ r; rf ], l));
              ])
       in
       Ast.Node { nname = n; fields = fs; clauses = cs; nloc = l });
    ]

let file : Ast.file G.t =
  let%map n = upper and ds = G.list_with_length ~length:3 decl and r = upper in
  { Ast.sname = n; imports = []; decls = ds; root = (r, l) }

let%expect_test "parse (print ast) = ast" =
  Qc.run file ~f:(fun f ->
      let text = Printer.print f in
      match Parser.file_of_string text with
      | f' -> if not (Ast.equal_file f f') then failwith ("round trip changed the AST:\n" ^ text)
      | exception Loc.Error (lc, m) ->
          failwith (Printf.sprintf "%d:%d: %s\n%s" lc.line lc.col m text));
  [%expect {| |}]
