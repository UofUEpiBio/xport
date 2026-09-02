module S = Gdecl_schema

let builtins = [ "Int"; "Float"; "Bool"; "String"; "Bytes"; "List"; "Option"; "Ref" ]

let rec show_ty = function
  | S.TInt -> "Int"
  | TFloat -> "Float"
  | TBool -> "Bool"
  | TString -> "String"
  | TBytes -> "Bytes"
  | TList t -> "List " ^ show_atom t
  | TOption t -> "Option " ^ show_atom t
  | TTuple ts -> "(" ^ String.concat ", " (List.map show_ty ts) ^ ")"
  | TRef n -> "Ref " ^ n
  | TData (n, []) -> n
  | TData (n, a) -> String.concat " " (n :: List.map show_atom a)
  | TVar v -> v

and show_atom t =
  match t with
  | TList _ | TOption _ | TRef _ | TData (_, _ :: _) -> "(" ^ show_ty t ^ ")"
  | _ -> show_ty t
;;

type kind =
  | KData of string list
  | KNode

let check (f : Ast.file) : S.t =
  let err = Loc.error in
  (match f.imports with
   | (n, l) :: _ ->
     err l "import %s: imports are not supported yet (a library is a single schema)" n
   | [] -> ());
  let kinds : (string, kind) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun d ->
       let name, loc, kind =
         match d with
         | Ast.Data { dname; params; dloc; _ } -> dname, dloc, KData params
         | Node { nname; nloc; _ } -> nname, nloc, KNode
       in
       if List.mem name builtins
       then err loc "`%s` is a builtin type name and cannot be redefined" name;
       if Hashtbl.mem kinds name then err loc "duplicate definition of type `%s`" name;
       Hashtbl.add kinds name kind)
    f.decls;
  let rec resolve params (t : Ast.ty) : S.ty =
    match t with
    | TVar (v, l) -> if List.mem v params then S.TVar v else err l "unknown type variable `%s`" v
    | TTuple (ts, _) -> S.TTuple (List.map (resolve params) ts)
    | TApp (n, args, l) ->
      let no_args () = if args <> [] then err l "`%s` takes no type arguments" n in
      (match n with
       | "Int" ->
         no_args ();
         S.TInt
       | "Float" ->
         no_args ();
         S.TFloat
       | "Bool" ->
         no_args ();
         S.TBool
       | "String" ->
         no_args ();
         S.TString
       | "Bytes" ->
         no_args ();
         S.TBytes
       | "List" | "Option" ->
         (match args with
          | [ a ] -> if n = "List" then S.TList (resolve params a) else S.TOption (resolve params a)
          | _ -> err l "`%s` takes exactly one type argument" n)
       | "Ref" ->
         (match args with
          | [ Ast.TApp (m, [], ml) ] ->
            (match Hashtbl.find_opt kinds m with
             | Some KNode -> S.TRef m
             | Some (KData _) -> err ml "Ref needs a node type, but `%s` is data" m
             | None -> err ml "unknown type `%s`" m)
          | _ -> err l "`Ref` takes exactly one node name")
       | _ ->
         (match Hashtbl.find_opt kinds n with
          | None -> err l "unknown type `%s`" n
          | Some KNode -> err l "`%s` is a node; refer to it with `Ref %s`" n n
          | Some (KData ps) ->
            if List.length ps <> List.length args
            then
              err l "`%s` expects %d type arguments, found %d" n (List.length ps) (List.length args);
            S.TData (n, List.map (resolve params) args)))
  in
  let dup_check what loc names =
    let seen = Hashtbl.create 8 in
    List.iter
      (fun n ->
         if Hashtbl.mem seen n then err loc "duplicate %s `%s`" what n;
         Hashtbl.add seen n ())
      names
  in
  let resolve_fields params (fs : Ast.field list) =
    List.iter (fun (f : Ast.field) -> ignore f) fs;
    let seen = Hashtbl.create 8 in
    List.map
      (fun (f : Ast.field) ->
         if Hashtbl.mem seen f.fname then err f.floc "duplicate field `%s`" f.fname;
         Hashtbl.add seen f.fname ();
         f.fname, resolve params f.fty)
      fs
  in
  let datas =
    List.filter_map
      (function
        | Ast.Data { dname; params; body; dloc } ->
          dup_check "type parameter" dloc params;
          let d_body =
            match body with
            | Ast.Record fs -> S.Record (resolve_fields params fs)
            | Sum vs ->
              let seen = Hashtbl.create 8 in
              S.Sum
                (List.map
                   (fun (v : Ast.variant) ->
                      if Hashtbl.mem seen v.vname
                      then err v.vloc "duplicate constructor `%s`" v.vname;
                      Hashtbl.add seen v.vname ();
                      { S.v_name = v.vname
                      ; v_payload =
                          (match v.vpayload with
                           | PPos ts -> S.Pos (List.map (resolve params) ts)
                           | PNamed fs -> S.Named (resolve_fields params fs))
                      })
                   vs)
          in
          Some { S.d_name = dname; d_params = params; d_body; d_pos = dloc.line, dloc.col }
