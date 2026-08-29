(* Name resolution, kind checking and invariant typing: Ast.file -> Schema.t.
   The first error found is raised as Loc.Error. *)
open Gdecl_rt
module S = Schema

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

type kind = KData of string list | KNode

let ast_loc_of_ty = function Ast.TApp (_, _, l) | TVar (_, l) | TTuple (_, l) -> l

let expr_loc : Ast.expr -> Loc.t = function
  | Int (_, l)
  | Float (_, l)
  | Str (_, l)
  | Bool (_, l)
  | Id (_, l)
  | Self l
  | Field (_, _, l)
  | Length (_, l)
  | Not (_, l)
  | IsSome (_, l)
  | Bin (_, _, _, l)
  | Forall (_, _, _, l)
  | Exists (_, _, _, l) ->
      l

let check (f : Ast.file) : S.t =
  let err = Loc.error in
  (* ---- imports ---- *)
  (match f.imports with
  | (n, l) :: _ -> err l "import %s: imports are not supported yet (a library is a single schema)" n
  | [] -> ());
  (* ---- declared names ---- *)
  let kinds : (string, kind) Hashtbl.t = Hashtbl.create 16 in
  List.iter
    (fun d ->
      let name, loc, kind =
        match d with
        | Ast.Data { dname; params; dloc; _ } -> (dname, dloc, KData params)
        | Node { nname; nloc; _ } -> (nname, nloc, KNode)
      in
      if List.mem name builtins then
        err loc "`%s` is a builtin type name and cannot be redefined" name;
      if Hashtbl.mem kinds name then err loc "duplicate definition of type `%s`" name;
      Hashtbl.add kinds name kind)
    f.decls;
  (* ---- types ---- *)
  let rec resolve params (t : Ast.ty) : S.ty =
    match t with
    | TVar (v, l) -> if List.mem v params then S.TVar v else err l "unknown type variable `%s`" v
    | TTuple (ts, _) -> S.TTuple (List.map (resolve params) ts)
    | TApp (n, args, l) -> (
        let no_args () = if args <> [] then err l "`%s` takes no type arguments" n in
        match n with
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
        | "List" | "Option" -> (
            match args with
            | [ a ] ->
                if n = "List" then S.TList (resolve params a) else S.TOption (resolve params a)
            | _ -> err l "`%s` takes exactly one type argument" n)
        | "Ref" -> (
            match args with
            | [ Ast.TApp (m, [], ml) ] -> (
                match Hashtbl.find_opt kinds m with
                | Some KNode -> S.TRef m
                | Some (KData _) -> err ml "Ref needs a node type, but `%s` is data" m
                | None -> err ml "unknown type `%s`" m)
            | _ -> err l "`Ref` takes exactly one node name")
        | _ -> (
            match Hashtbl.find_opt kinds n with
            | None -> err l "unknown type `%s`" n
            | Some KNode -> err l "`%s` is a node; refer to it with `Ref %s`" n n
            | Some (KData ps) ->
                if List.length ps <> List.length args then
                  err l "`%s` expects %d type arguments, found %d" n (List.length ps)
                    (List.length args);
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
        (f.fname, resolve params f.fty))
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
                         if Hashtbl.mem seen v.vname then
                           err v.vloc "duplicate constructor `%s`" v.vname;
                         Hashtbl.add seen v.vname ();
                         {
                           S.v_name = v.vname;
                           v_payload =
                             (match v.vpayload with
                             | PPos ts -> S.Pos (List.map (resolve params) ts)
                             | PNamed fs -> S.Named (resolve_fields params fs));
                         })
                       vs)
            in
            Some { S.d_name = dname; d_params = params; d_body }
        | Node _ -> None)
      f.decls
  in
  (* ---- data must be finite: some constructor must not need the type itself ---- *)
  let productive = Hashtbl.create 8 in
  let rec ty_prod = function
    | S.TData (n, _) -> Hashtbl.mem productive n
    | TTuple ts -> List.for_all ty_prod ts
    | _ -> true (* scalars, List, Option (can be empty), Ref (an id), variables *)
  in
  let body_prod (d : S.data) =
    match d.d_body with
    | Record fs -> List.for_all (fun (_, t) -> ty_prod t) fs
    | Sum vs ->
        List.exists
          (fun (v : S.variant) ->
            match v.v_payload with
            | Pos ts -> List.for_all ty_prod ts
            | Named fs -> List.for_all (fun (_, t) -> ty_prod t) fs)
          vs
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (d : S.data) ->
        if (not (Hashtbl.mem productive d.d_name)) && body_prod d then (
          Hashtbl.add productive d.d_name ();
          changed := true))
      datas
  done;
  List.iter
    (function
      | Ast.Data { dname; dloc; _ } when not (Hashtbl.mem productive dname) ->
          err dloc
            "data type `%s` has no finite values: every constructor needs a `%s` inside itself"
            dname dname
      | _ -> ())
    f.decls;
  (* ---- root ---- *)
  let rname, rloc = f.root in
  (match Hashtbl.find_opt kinds rname with
  | Some KNode -> ()
  | Some (KData _) -> err rloc "root must be a node, but `%s` is data" rname
  | None -> err rloc "unknown root node `%s`" rname);
  (* ---- nodes (fields first, so clauses can look at every node) ---- *)
  let node_fields : (string, (string * S.ty) list) Hashtbl.t = Hashtbl.create 8 in
  List.iter
    (function
      | Ast.Node { nname; fields; _ } ->
          Hashtbl.replace node_fields nname (resolve_fields [] fields)
      | Data _ -> ())
    f.decls;
  let find_data n = List.find (fun (d : S.data) -> d.d_name = n) datas in
  let index_of name l =
    let rec go i = function
      | [] -> None
      | (n, _) :: r -> if n = name then Some i else go (i + 1) r
    in
    go 0 l
  in
  (* ---- expressions ---- *)
  let rec infer (env : (string * S.ty) list) self (e : Ast.expr) : S.expr * S.ty =
    let loc = expr_loc e in
    let expect t' (e', t) what =
      if t <> t' then err loc "%s must be %s, found %s" what (show_ty t') (show_ty t);
      e'
    in
    match e with
    | Int (i, _) -> (ELit (Int i), TInt)
    | Float (x, _) -> (ELit (Float x), TFloat)
    | Str (s, _) -> (ELit (Str s), TString)
    | Bool (b, _) -> (ELit (Bool b), TBool)
    | Id (x, _) -> (
        match List.assoc_opt x env with
        | Some t -> (EVar x, t)
        | None -> err loc "unbound name `%s`" x)
    | Self _ -> (ESelf, TRef self)
    | Field (e1, f, _) -> (
        let e1', t1 = infer env self e1 in
        match t1 with
        | TRef m -> (
            let fs = Hashtbl.find node_fields m in
            match index_of f fs with
            | Some i -> (EFieldRef (e1', m, i), List.assoc f fs)
            | None -> err loc "node `%s` has no field `%s`" m f)
        | TData (n, args) -> (
            let d = find_data n in
            match d.d_body with
            | Record fs -> (
                match index_of f fs with
                | Some i ->
                    let env = List.combine d.d_params args in
                    (EFieldRec (e1', i), Validate.subst env (List.assoc f fs))
                | None -> err loc "`%s` has no field `%s`" n f)
            | Sum _ -> err loc "cannot access field `%s` of `%s`: it is a sum type" f n)
        | t -> err loc "cannot access field `%s` of a value of type %s" f (show_ty t))
    | Length (e1, _) -> (
        let e1', t1 = infer env self e1 in
        match t1 with
        | TList _ | TString | TBytes -> (ELength e1', TInt)
        | t -> err loc "`length` needs a List, String or Bytes, found %s" (show_ty t))
    | Not (e1, _) -> (ENot (expect TBool (infer env self e1) "the operand of `not`"), TBool)
    | IsSome (e1, _) -> (
        let e1', t1 = infer env self e1 in
        match t1 with
        | TOption _ -> (EIsSome e1', TBool)
        | t -> err loc "`is_some` needs an Option, found %s" (show_ty t))
    | Bin (op, a, b, _) -> (
        let a', ta = infer env self a and b', tb = infer env self b in
        let sop : S.binop =
          match op with
          | Add -> Add
          | Sub -> Sub
          | Mul -> Mul
          | Eq -> Eq
          | Ne -> Ne
          | Lt -> Lt
          | Le -> Le
          | Gt -> Gt
          | Ge -> Ge
          | And -> And
          | Or -> Or
        in
        match op with
        | And | Or ->
            let a' = expect TBool (a', ta) "the left side of a boolean operator" in
            let b' = expect TBool (b', tb) "the right side of a boolean operator" in
            (EBin (sop, a', b'), TBool)
        | Add | Sub | Mul ->
            let a' = expect TInt (a', ta) "the left side of arithmetic" in
            let b' = expect TInt (b', tb) "the right side of arithmetic" in
            (EBin (sop, a', b'), TInt)
        | Eq | Ne ->
            if ta <> tb then err loc "cannot compare %s with %s" (show_ty ta) (show_ty tb);
            (EBin (sop, a', b'), TBool)
        | Lt | Le | Gt | Ge ->
            if ta <> tb then err loc "cannot compare %s with %s" (show_ty ta) (show_ty tb);
            (match ta with
            | TInt | TFloat | TString -> ()
            | t -> err loc "values of type %s cannot be ordered" (show_ty t));
            (EBin (sop, a', b'), TBool))
    | Forall (x, l, body, _) | Exists (x, l, body, _) -> (
        let l', tl = infer env self l in
        match tl with
        | TList t ->
            let body' = expect TBool (infer ((x, t) :: env) self body) "the body of a quantifier" in
            ( (match e with Forall _ -> EForall (x, l', body') | _ -> EExists (x, l', body')),
              TBool )
        | t -> err loc "a quantifier ranges over a List, found %s" (show_ty t))
  in
  (* ---- nodes ---- *)
  let nodes =
    List.filter_map
      (function
        | Ast.Node { nname; clauses; nloc; _ } ->
            let fields = Hashtbl.find node_fields nname in
            let seen = Hashtbl.create 4 in
            let clauses =
              List.map
                (function
                  | Ast.Invariant (n, e, l) ->
                      if Hashtbl.mem seen n then err l "duplicate invariant `%s`" n;
                      Hashtbl.add seen n ();
                      let e', t = infer fields nname e in
                      if t <> TBool then err l "invariant `%s` must be Bool, found %s" n (show_ty t);
                      S.Invariant (n, e')
                  | Acyclic (fl, l) -> (
                      match List.assoc_opt fl fields with
                      | None -> err l "node `%s` has no field `%s`" nname fl
                      | Some (TRef m | TOption (TRef m) | TList (TRef m)) when m = nname ->
                          S.Acyclic fl
                      | Some t ->
                          err l
                            "`acyclic %s` needs a field of type Ref %s, Option (Ref %s) or List \
                             (Ref %s), found %s"
                            fl nname nname nname (show_ty t))
                  | Unique (fl, path, l) -> (
                      if not (List.mem_assoc fl fields) then
                        err l "node `%s` has no field `%s`" nname fl;
                      match path with
                      | [ r; rf ] when r = rname -> (
                          match List.assoc_opt rf (Hashtbl.find node_fields rname) with
                          | Some (TList (TRef m)) when m = nname -> S.Unique (fl, r, rf)
                          | _ ->
                              err l "`%s.%s` must be a List (Ref %s) for `unique ... within`" r rf
                                nname)
                      | _ ->
                          err l
                            "`unique ... within` needs a path Root.field, where Root is the root \
                             node `%s`"
                            rname))
                clauses
            in
            ignore nloc;
            Some { S.n_name = nname; n_fields = fields; n_clauses = clauses }
        | Data _ -> None)
      f.decls
  in
  { S.name = f.sname; datas; nodes; root = rname }

let of_string src = check (Parser.file_of_string src)
