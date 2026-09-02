open! Base

type loc = Loc.t [@@deriving equal]

type ty =
  | TApp of string * ty list * loc (* Int, List a, Ref N, Pair a b, a data name, ... *)
  | TVar of string * loc
  | TTuple of ty list * loc
[@@deriving equal]

type field =
  { fname : string
  ; fty : ty
  ; floc : loc
  }
[@@deriving equal]

type payload =
  | PPos of ty list
  | PNamed of field list
[@@deriving equal]

type variant =
  { vname : string
  ; vpayload : payload
  ; vloc : loc
  }
[@@deriving equal]

type body =
  | Sum of variant list
  | Record of field list
[@@deriving equal]

type decl =
  | Data of
      { dname : string
      ; params : string list
      ; body : body
      ; dloc : loc
      }
  | Node of
      { nname : string
      ; fields : field list
      ; acyclic : (string * loc) list
      ; nloc : loc
      }
[@@deriving equal]

type file =
  { sname : string
  ; imports : (string * loc) list
  ; decls : decl list
  ; root : string * loc
  }
[@@deriving equal]
