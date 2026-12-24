type expr =
  | Id of string
  | Str of string
  | Sym of string
  | Int of int
  | Lit of string
  | Call of expr * arg list
  | Dot of expr * string
  | Index of expr * expr
  | Tuple of expr list
  | Vector of expr list
  | Lambda of string list * expr list
  | Function of string * string list * expr list
  | If of expr * expr list * expr list
  | Assign of expr * expr
  | Binary of string * expr * expr
  | Unary of string * expr
  | Block of expr list
  | Struct of struct_def
  | Module of string * expr list
  | Raw of string

and arg =
  { name : string option
  ; value : expr
  }

and struct_def =
  { is_mutable : bool
  ; name : string
  ; super : string option
  ; fields : (string * string option) list
  ; members : expr list
  }

val syntactic : string -> bool
val name : string -> string
val string : string -> string
val symbol : string -> expr
val arg : expr -> arg
val named : string -> expr -> arg
val call : string -> expr list -> expr
val print : ?width:int -> expr -> string
