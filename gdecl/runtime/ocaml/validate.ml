(* Generic validation of a document against a schema: structural checks first (every ref resolves to
   the right node type, shapes match), then declared invariants, if the structure is sound.
   Messages are located (`Func#3.params[1].ty: ...`) and must match the C++ runtime byte for byte,
   since a test compares the two. *)
open Value
open Schema

let ty_name = function
  | TInt -> "Int"
  | TFloat -> "Float"
  | TBool -> "Bool"
  | TString -> "String"
  | TBytes -> "Bytes"
  | TList _ -> "List"
  | TOption _ -> "Option"
  | TTuple ts -> Printf.sprintf "tuple of %d" (List.length ts)
  | TRef n -> "Ref " ^ n
  | TData (n, _) -> n
  | TVar n -> n

let rec subst env = function
  | TVar v -> ( match List.assoc_opt v env with Some t -> t | None -> TVar v)
  | TList t -> TList (subst env t)
  | TOption t -> TOption (subst env t)
  | TTuple ts -> TTuple (List.map (subst env) ts)
  | TData (n, a) -> TData (n, List.map (subst env) a)
  | t -> t

let structural (s : Schema.t) (nodes : Value.t list) (root : int64) : string list =
  let errs = ref [] in
  let err fmt = Printf.ksprintf (fun m -> errs := m :: !errs) fmt in
  let node_defs = Array.of_list s.nodes in
  let nn = List.length nodes in
  let nodes = Array.of_list nodes in
  let tags = Array.make nn (-1) in
  Array.iteri
    (fun i v ->
      match v with
      | Arr (Int t :: _) ->
          if Int64.compare t 0L >= 0 && Int64.compare t (Int64.of_int (Array.length node_defs)) < 0
          then tags.(i) <- Int64.to_int t
          else
            err "node[%d]: type tag %Ld out of range (%d node types)" i t (Array.length node_defs)
      | v -> err "node[%d]: expected a list starting with a type tag, found %s" i (describe v))
    nodes;
  let name_of id = node_defs.(tags.(id)).n_name in
  let check_ref path n (v : Value.t) =
    match v with
    | Int r ->
        if Int64.compare r 0L < 0 || Int64.compare r (Int64.of_int nn) >= 0 then
          err "%s: ref %Ld out of range (%d nodes)" path r nn
        else
          let r = Int64.to_int r in
          if tags.(r) < 0 then err "%s: ref %d is not a valid node, expected a %s" path r n
          else if node_defs.(tags.(r)).n_name <> n then
            err "%s: ref %d is a %s, expected a %s" path r (name_of r) n
    | v -> err "%s: expected Ref %s, found %s" path n (describe v)
  in
  let rec check path ty (v : Value.t) =
    match (ty, v) with
    | TInt, Int _ | TFloat, Float _ | TBool, Bool _ | TString, Str _ | TBytes, Bytes _ -> ()
    | (TInt | TFloat | TBool | TString | TBytes), v ->
        err "%s: expected %s, found %s" path (ty_name ty) (describe v)
    | TList t, Arr l -> List.iteri (fun i x -> check (Printf.sprintf "%s[%d]" path i) t x) l
    | TList _, v -> err "%s: expected List, found %s" path (describe v)
    | TOption _, Null -> ()
    | TOption t, Arr [ x ] -> check (path ^ ".some") t x
    | TOption _, v ->
        err "%s: expected Option (null or a one-element list), found %s" path (describe v)
    | TTuple ts, Arr l when List.length l = List.length ts ->
        List.iteri (fun i (t, x) -> check (Printf.sprintf "%s[%d]" path i) t x) (List.combine ts l)
    | TTuple ts, v -> err "%s: expected tuple of %d, found %s" path (List.length ts) (describe v)
    | TRef n, v -> check_ref path n v
    | TVar _, _ -> err "%s: unresolved type variable" path
    | TData (n, args), v -> (
        match find_data s n with
        | None -> err "%s: unknown data type %s" path n
        | Some d -> (
            let env = List.combine d.d_params args in
            let fields path fs (l : Value.t list) =
              List.iter2 (fun (fname, t) x -> check (path ^ "." ^ fname) (subst env t) x) fs l
            in
            match (d.d_body, v) with
            | Record fs, Arr l when List.length l = List.length fs -> fields path fs l
            | Record fs, v ->
                err "%s: expected record of %d fields, found %s" path (List.length fs) (describe v)
            | Sum vs, Arr (Int t :: rest) -> (
                if Int64.compare t 0L < 0 || Int64.compare t (Int64.of_int (List.length vs)) >= 0
                then
                  err "%s: tag %Ld out of range for %s (%d constructors)" path t n (List.length vs)
                else
                  let c = List.nth vs (Int64.to_int t) in
                  match c.v_payload with
                  | Pos ts ->
                      if List.length rest <> List.length ts then
                        err "%s: %s expects %d fields, found %d" path c.v_name (List.length ts)
                          (List.length rest)
                      else
                        List.iteri
                          (fun i (t, x) ->
                            check (Printf.sprintf "%s.%s[%d]" path c.v_name i) (subst env t) x)
                          (List.combine ts rest)
                  | Named fs ->
                      if List.length rest <> List.length fs then
                        err "%s: %s expects %d fields, found %d" path c.v_name (List.length fs)
                          (List.length rest)
                      else fields (path ^ "." ^ c.v_name) fs rest)
            | Sum _, v ->
                err "%s: expected a variant of %s (a list starting with a tag), found %s" path n
                  (describe v)))
  in
  Array.iteri
    (fun i v ->
      if tags.(i) >= 0 then
        match v with
        | Arr (_ :: fields) ->
            let nd = node_defs.(tags.(i)) in
            let path = Printf.sprintf "%s#%d" nd.n_name i in
            if List.length fields <> List.length nd.n_fields then
              err "%s: expected %d fields, found %d" path (List.length nd.n_fields)
                (List.length fields)
            else List.iter2 (fun (fname, t) x -> check (path ^ "." ^ fname) t x) nd.n_fields fields
        | _ -> ())
    nodes;
  (if Int64.compare root 0L < 0 || Int64.compare root (Int64.of_int nn) >= 0 then
     err "root: ref %Ld out of range (%d nodes)" root nn
   else
     let r = Int64.to_int root in
     if tags.(r) < 0 then err "root: node %d is not a valid node, expected a %s" r s.root
     else if name_of r <> s.root then
       err "root: node %d is a %s, expected a %s" r (name_of r) s.root);
  List.rev !errs

(* ---- invariants ---- *)

let rec veq (a : Value.t) (b : Value.t) =
  match (a, b) with
  | Float x, Float y -> x = y
  | Arr x, Arr y -> List.equal veq x y
  | _ -> Value.equal a b

let cmp_values (a : Value.t) (b : Value.t) =
  match (a, b) with
  | Int x, Int y -> Int64.compare x y
  | Float x, Float y -> if x < y then -1 else if x > y then 1 else 0
  | Str x, Str y -> String.compare x y
  | _ -> failwith "invariant: ordered comparison of unordered values"

let invariants (s : Schema.t) (nodes : Value.t list) (root : int) : string list =
  let errs = ref [] in
  let err fmt = Printf.ksprintf (fun m -> errs := m :: !errs) fmt in
  let node_defs = Array.of_list s.nodes in
  let nodes = Array.of_list nodes in
  let fields id = match nodes.(id) with Arr (_ :: f) -> f | _ -> [] in
  let tag id = match nodes.(id) with Arr (Int t :: _) -> Int64.to_int t | _ -> -1 in
  let label id = Printf.sprintf "%s#%d" node_defs.(tag id).n_name id in
  let rec eval env self e : Value.t =
    let ev = eval env self in
    let truthy e = match ev e with Bool b -> b | _ -> false in
    match e with
    | ELit v -> v
    | EVar x -> List.assoc x env
    | ESelf -> Int (Int64.of_int self)
    | EFieldRef (e, _, i) -> (
        match ev e with
        | Int id -> List.nth (fields (Int64.to_int id)) i
        | _ -> failwith "invariant: not a ref")
    | EFieldRec (e, i) -> (
        match ev e with Arr l -> List.nth l i | _ -> failwith "invariant: not a record")
    | ELength e -> (
        match ev e with
        | Arr l -> Int (Int64.of_int (List.length l))
        | Str x | Bytes x -> Int (Int64.of_int (String.length x))
        | _ -> failwith "invariant: length of a non-collection")
    | ENot e -> Bool (not (truthy e))
    | EIsSome e -> ( match ev e with Arr [ _ ] -> Bool true | _ -> Bool false)
    | EBin (And, a, b) -> Bool (truthy a && truthy b)
    | EBin (Or, a, b) -> Bool (truthy a || truthy b)
    | EBin (((Add | Sub | Mul) as o), a, b) -> (
        match (ev a, ev b) with
        | Int x, Int y ->
            Int (match o with Add -> Int64.add x y | Sub -> Int64.sub x y | _ -> Int64.mul x y)
        | _ -> failwith "invariant: arithmetic on non-integers")
    | EBin (Eq, a, b) -> Bool (veq (ev a) (ev b))
    | EBin (Ne, a, b) -> Bool (not (veq (ev a) (ev b)))
    | EBin (o, a, b) ->
        let c = cmp_values (ev a) (ev b) in
        (* with NaN every ordered comparison is false, as in IEEE *)
        let nan =
          match (ev a, ev b) with
          | Float x, _ when Float.is_nan x -> true
          | _, Float y when Float.is_nan y -> true
          | _ -> false
        in
        Bool ((not nan) && match o with Lt -> c < 0 | Le -> c <= 0 | Gt -> c > 0 | _ -> c >= 0)
    | EForall (x, l, b) -> (
        match ev l with
        | Arr items ->
            Bool (List.for_all (fun it -> eval ((x, it) :: env) self b = Bool true) items)
        | _ -> failwith "invariant: forall over a non-list")
    | EExists (x, l, b) -> (
        match ev l with
        | Arr items -> Bool (List.exists (fun it -> eval ((x, it) :: env) self b = Bool true) items)
        | _ -> failwith "invariant: exists over a non-list")
  in
  let field_index nd f =
    let rec go i = function
      | [] -> failwith "no such field"
      | (n, _) :: r -> if n = f then i else go (i + 1) r
    in
    go 0 nd.n_fields
  in
  let rec refs_of (v : Value.t) =
    match v with Int r -> [ Int64.to_int r ] | Arr l -> List.concat_map refs_of l | _ -> []
  in
  Array.iteri
    (fun id _ ->
      let nd = node_defs.(tag id) in
      List.iter
        (function
          | Invariant (name, e) ->
              let env = List.map2 (fun (n, _) v -> (n, v)) nd.n_fields (fields id) in
              if eval env id e <> Bool true then err "%s: invariant %s violated" (label id) name
          | Acyclic f ->
              let fi = field_index nd f in
              let next n = refs_of (List.nth (fields n) fi) in
              let seen = Hashtbl.create 16 in
              let rec reaches n =
                List.exists
                  (fun m ->
                    m = id
                    ||
                    if Hashtbl.mem seen m then false
                    else (
                      Hashtbl.add seen m ();
                      reaches m))
                  (next n)
              in
              if reaches id then err "%s: cycle through field %s" (label id) f
          | Unique (f, rn, rf) ->
              let fi = field_index nd f in
              let rnd = node_defs.(tag root) in
              let listed = refs_of (List.nth (fields root) (field_index rnd rf)) in
              if List.mem id listed then begin
                let mine = List.nth (fields id) fi in
                let earlier =
                  List.find_opt
                    (fun o -> o <> id && tag o = tag id && veq (List.nth (fields o) fi) mine)
                    (let rec upto = function
                       | [] -> []
                       | x :: r -> if x = id then [] else x :: upto r
                     in
                     upto listed)
                in
                match earlier with
                | Some o ->
                    err "%s: %s = %s duplicates %s (unique %s within %s.%s)" (label id) f
                      (Value_sexp.to_string mine) (label o) f rn rf
                | None -> ()
              end)
        nd.n_clauses)
    nodes;
  List.rev !errs

(* ---- entry points ---- *)

let check (s : Schema.t) (doc : Value.t) : string list =
  match doc with
  | Arr [ Str sname; Int root; Arr nodes ] -> (
      if sname <> s.name then
        [ Printf.sprintf "document: schema is \"%s\", expected \"%s\"" sname s.name ]
      else
        match structural s nodes root with
        | [] -> invariants s nodes (Int64.to_int root)
        | errs -> errs)
  | _ -> [ "document: expected (schema root nodes)" ]
