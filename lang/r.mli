type expr =
  | Id of string
  | Str of string
  | Int of int
  | Lit of string
  | Call of expr * arg list
  | Dollar of expr * string
  | Index of expr * expr
  | Fun of (string * expr option) list * expr list
  | If of expr * expr list * expr list
  | Assign of expr * expr
  | Super_assign of expr * expr
  | Binary of string * expr * expr
  | Unary of string * expr
  | Block of expr list
  | Raw of string

and arg =
  { name : string option
  ; value : expr
  }

val syntactic : string -> bool
val name : string -> string
val string : string -> string
val arg : expr -> arg
val named : string -> expr -> arg
val call : string -> expr list -> expr
val print : ?width:int -> expr -> string
