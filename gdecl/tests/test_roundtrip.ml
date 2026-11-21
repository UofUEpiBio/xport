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
      [ (let%map n = G.of_list [ "Int"; "Float"; "Bool"; "String"; "Bytes"; "A"; "Foo" ] in
         Ast.TApp (n, [], l))
      ; (let%map v = lower in
         Ast.TVar (v, l))
      ]
  in
  if d = 0
  then leaf
  else (
    let sub = ty (d - 1) in
    G.union
      [ leaf
      ; (let%map t = sub in
         Ast.TApp ("List", [ t ], l))
      ; (let%map t = sub in
         Ast.TApp ("Option", [ t ], l))
      ; (let%map t = upper
         and u = sub in
         Ast.TApp ("Ref", [ Ast.TApp (t, [], l) ], l)
         |> fun r ->
         ignore u;
         r)
      ; (let%map n = upper
         and a = sub
         and b = sub in
         Ast.TApp (n, [ a; b ], l))
      ; (let%map a = sub
         and b = sub in
         Ast.TTuple ([ a; b ], l))
      ])
;;

let fields : Ast.field list G.t =
  G.list_with_length
    ~length:2
    (let%map n = lower
     and t = ty 2 in
     { Ast.fname = n; fty = t; floc = l })
  |> G.bind ~f:(fun l -> G.return l)
;;

let decl : Ast.decl G.t =
  G.union
    [ (let%map n = upper
       and ps = G.list_with_length ~length:1 lower
       and fs = fields in
       Ast.Data { dname = n; params = ps; body = Record fs; dloc = l })
    ; (let%map n = upper
       and vs =
         G.list_with_length
           ~length:2
           (let%bind vn = upper in
            G.union
              [ (let%map ts = G.list_with_length ~length:2 (ty 1) in
                 { Ast.vname = vn; vpayload = PPos ts; vloc = l })
              ; (let%map fs = fields in
                 { Ast.vname = vn; vpayload = PNamed fs; vloc = l })
              ; G.return { Ast.vname = vn; vpayload = PPos []; vloc = l }
              ])
       in
       Ast.Data { dname = n; params = []; body = Sum vs; dloc = l })
    ; (let%map n = upper
       and fs = fields
       and cs =
         G.list_with_length
           ~length:2
           (let%map f = lower in
            f, l)
       in
       Ast.Node { nname = n; fields = fs; acyclic = cs; nloc = l })
    ]
;;

let file : Ast.file G.t =
  let%map n = upper
  and ds = G.list_with_length ~length:3 decl
  and r = upper in
  { Ast.sname = n; imports = []; decls = ds; root = r, l }
;;

let%expect_test "parse (print ast) = ast" =
  Qc.run file ~f:(fun f ->
    let text = Printer.print f in
    match Parser.file_of_string text with
    | f' -> if not (Ast.equal_file f f') then failwith ("round trip changed the AST:\n" ^ text)
    | exception Loc.Error (lc, m) -> failwith (Printf.sprintf "%d:%d: %s\n%s" lc.line lc.col m text));
  [%expect {| |}]
;;
