(* The checked schema: what the compiler produces and what generated code embeds (as sexp text) so
   that validation is one generic interpreter per language. Names are resolved; node tags are
   the index in [nodes]. *)

type ty =
  | TInt
  | TFloat
  | TBool
  | TString
  | TBytes
  | TList of ty
  | TOption of ty
  | TTuple of ty list
  | TRef of string (* a node name *)
  | TData of string * ty list
  | TVar of string

type payload = Pos of ty list | Named of (string * ty) list
type variant = { v_name : string; v_payload : payload }
type body = Sum of variant list | Record of (string * ty) list
type data = { d_name : string; d_params : string list; d_body : body }
type binop = Add | Sub | Mul | Eq | Ne | Lt | Le | Gt | Ge | And | Or

type expr =
  | ELit of Value.t
  | EVar of string
  | ESelf
  | EFieldRef of expr * string * int (* through a Ref to the named node, field index *)
  | EFieldRec of expr * int (* a record-shaped data value, field index *)
  | ELength of expr
  | ENot of expr
  | EIsSome of expr
  | EBin of binop * expr * expr
  | EForall of string * expr * expr
  | EExists of string * expr * expr

type clause =
  | Invariant of string * expr
  | Acyclic of string
  | Unique of string * string * string (* field, root node, root field *)

type node = { n_name : string; n_fields : (string * ty) list; n_clauses : clause list }
type t = { name : string; datas : data list; nodes : node list; root : string }

let find_data s n = List.find_opt (fun d -> d.d_name = n) s.datas
let find_node s n = List.find_opt (fun d -> d.n_name = n) s.nodes

let node_index s n =
  let rec go i = function [] -> None | x :: r -> if x.n_name = n then Some i else go (i + 1) r in
  go 0 s.nodes

(* ---- to / from Value (the sexp form generated code embeds) ---- *)

open Value

let str s = Str s
let tag s l = Arr (Str s :: l)

let rec ty_to_value = function
  | TInt -> Str "Int"
  | TFloat -> Str "Float"
  | TBool -> Str "Bool"
  | TString -> Str "String"
  | TBytes -> Str "Bytes"
  | TList t -> tag "List" [ ty_to_value t ]
  | TOption t -> tag "Option" [ ty_to_value t ]
  | TTuple ts -> tag "Tuple" [ Arr (List.map ty_to_value ts) ]
  | TRef n -> tag "Ref" [ Str n ]
  | TData (n, a) -> tag "Data" [ Str n; Arr (List.map ty_to_value a) ]
  | TVar n -> tag "Var" [ Str n ]

let fields_to_value l = Arr (List.map (fun (n, t) -> Arr [ Str n; ty_to_value t ]) l)

let binop_name = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Eq -> "=="
  | Ne -> "!="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | And -> "&&"
  | Or -> "||"

let binops = [ Add; Sub; Mul; Eq; Ne; Lt; Le; Gt; Ge; And; Or ]

let rec expr_to_value = function
  | ELit v -> tag "lit" [ v ]
  | EVar n -> tag "var" [ Str n ]
  | ESelf -> Str "self"
  | EFieldRef (e, n, i) -> tag "fref" [ expr_to_value e; Str n; Int (Int64.of_int i) ]
  | EFieldRec (e, i) -> tag "frec" [ expr_to_value e; Int (Int64.of_int i) ]
  | ELength e -> tag "len" [ expr_to_value e ]
  | ENot e -> tag "not" [ expr_to_value e ]
  | EIsSome e -> tag "some" [ expr_to_value e ]
  | EBin (o, a, b) -> tag "bin" [ Str (binop_name o); expr_to_value a; expr_to_value b ]
  | EForall (x, l, b) -> tag "forall" [ Str x; expr_to_value l; expr_to_value b ]
  | EExists (x, l, b) -> tag "exists" [ Str x; expr_to_value l; expr_to_value b ]

let clause_to_value = function
  | Invariant (n, e) -> tag "invariant" [ Str n; expr_to_value e ]
  | Acyclic f -> tag "acyclic" [ Str f ]
  | Unique (f, r, rf) -> tag "unique" [ Str f; Str r; Str rf ]

let to_value s =
  let payload = function
    | Pos ts -> tag "pos" [ Arr (List.map ty_to_value ts) ]
    | Named fs -> tag "named" [ fields_to_value fs ]
  in
  let data d =
    let body =
      match d.d_body with
      | Sum vs ->
          tag "sum" [ Arr (List.map (fun v -> Arr [ Str v.v_name; payload v.v_payload ]) vs) ]
      | Record fs -> tag "record" [ fields_to_value fs ]
    in
    Arr [ Str d.d_name; Arr (List.map str d.d_params); body ]
  in
  let node n =
    Arr [ Str n.n_name; fields_to_value n.n_fields; Arr (List.map clause_to_value n.n_clauses) ]
  in
  Arr [ Str s.name; Arr (List.map data s.datas); Arr (List.map node s.nodes); Str s.root ]

exception Bad of string

let bad what = raise (Bad ("bad schema: " ^ what))

let rec ty_of_value = function
  | Str "Int" -> TInt
  | Str "Float" -> TFloat
  | Str "Bool" -> TBool
  | Str "String" -> TString
  | Str "Bytes" -> TBytes
  | Arr [ Str "List"; t ] -> TList (ty_of_value t)
  | Arr [ Str "Option"; t ] -> TOption (ty_of_value t)
  | Arr [ Str "Tuple"; Arr ts ] -> TTuple (List.map ty_of_value ts)
  | Arr [ Str "Ref"; Str n ] -> TRef n
  | Arr [ Str "Data"; Str n; Arr a ] -> TData (n, List.map ty_of_value a)
  | Arr [ Str "Var"; Str n ] -> TVar n
  | _ -> bad "type"

let fields_of_value = function
  | Arr l -> List.map (function Arr [ Str n; t ] -> (n, ty_of_value t) | _ -> bad "field") l
  | _ -> bad "fields"

let int_of = function Int i -> Int64.to_int i | _ -> bad "int"

let rec expr_of_value = function
  | Arr [ Str "lit"; v ] -> ELit v
  | Arr [ Str "var"; Str n ] -> EVar n
  | Str "self" -> ESelf
  | Arr [ Str "fref"; e; Str n; i ] -> EFieldRef (expr_of_value e, n, int_of i)
  | Arr [ Str "frec"; e; i ] -> EFieldRec (expr_of_value e, int_of i)
  | Arr [ Str "len"; e ] -> ELength (expr_of_value e)
  | Arr [ Str "not"; e ] -> ENot (expr_of_value e)
  | Arr [ Str "some"; e ] -> EIsSome (expr_of_value e)
  | Arr [ Str "bin"; Str o; a; b ] -> (
      match List.find_opt (fun x -> binop_name x = o) binops with
      | Some o -> EBin (o, expr_of_value a, expr_of_value b)
      | None -> bad "operator")
  | Arr [ Str "forall"; Str x; l; b ] -> EForall (x, expr_of_value l, expr_of_value b)
  | Arr [ Str "exists"; Str x; l; b ] -> EExists (x, expr_of_value l, expr_of_value b)
  | _ -> bad "expression"

let clause_of_value = function
  | Arr [ Str "invariant"; Str n; e ] -> Invariant (n, expr_of_value e)
  | Arr [ Str "acyclic"; Str f ] -> Acyclic f
  | Arr [ Str "unique"; Str f; Str r; Str rf ] -> Unique (f, r, rf)
  | _ -> bad "clause"

let of_value_exn = function
  | Arr [ Str name; Arr datas; Arr nodes; Str root ] ->
      let payload = function
        | Arr [ Str "pos"; Arr ts ] -> Pos (List.map ty_of_value ts)
        | Arr [ Str "named"; fs ] -> Named (fields_of_value fs)
        | _ -> bad "payload"
      in
      let data = function
        | Arr [ Str d_name; Arr ps; body ] ->
            let d_params = List.map (function Str p -> p | _ -> bad "param") ps in
            let d_body =
              match body with
              | Arr [ Str "sum"; Arr vs ] ->
                  Sum
                    (List.map
                       (function
                         | Arr [ Str v_name; p ] -> { v_name; v_payload = payload p }
                         | _ -> bad "variant")
                       vs)
              | Arr [ Str "record"; fs ] -> Record (fields_of_value fs)
              | _ -> bad "data body"
            in
            { d_name; d_params; d_body }
        | _ -> bad "data"
      in
      let node = function
        | Arr [ Str n_name; fs; Arr cl ] ->
            { n_name; n_fields = fields_of_value fs; n_clauses = List.map clause_of_value cl }
        | _ -> bad "node"
      in
      { name; datas = List.map data datas; nodes = List.map node nodes; root }
  | _ -> bad "schema"

let of_value v = try Ok (of_value_exn v) with Bad m -> Error m
let to_sexp s = Value_sexp.to_string_pretty (to_value s)
let of_sexp text = match Value_sexp.of_string text with Error e -> Error e | Ok v -> of_value v
