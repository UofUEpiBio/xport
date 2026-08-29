open! Base

(* Surface syntax. Names are unresolved here; [Check] resolves them into a {!Gdecl_rt.Schema.t}. *)
type loc = Loc.t [@@deriving equal]

type ty =
  | TApp of string * ty list * loc (* Int, List a, Ref N, Pair a b, a data name, ... *)
  | TVar of string * loc
  | TTuple of ty list * loc
[@@deriving equal]

type binop = Add | Sub | Mul | Eq | Ne | Lt | Le | Gt | Ge | And | Or [@@deriving equal]

type expr =
  | Int of int64 * loc
  | Float of float * loc
  | Str of string * loc
  | Bool of bool * loc
  | Id of string * loc
  | Self of loc
  | Field of expr * string * loc
  | Length of expr * loc
  | Not of expr * loc
  | IsSome of expr * loc
  | Bin of binop * expr * expr * loc
  | Forall of string * expr * expr * loc
  | Exists of string * expr * expr * loc
[@@deriving equal]

type field = { fname : string; fty : ty; floc : loc } [@@deriving equal]
type payload = PPos of ty list | PNamed of field list [@@deriving equal]
type variant = { vname : string; vpayload : payload; vloc : loc } [@@deriving equal]
type body = Sum of variant list | Record of field list [@@deriving equal]

type clause =
  | Invariant of string * expr * loc
  | Acyclic of string * loc
  | Unique of string * string list * loc
[@@deriving equal]

type decl =
  | Data of { dname : string; params : string list; body : body; dloc : loc }
  | Node of { nname : string; fields : field list; clauses : clause list; nloc : loc }
[@@deriving equal]

type file = {
  sname : string;
  imports : (string * loc) list;
  decls : decl list;
  root : string * loc;
}
[@@deriving equal]
