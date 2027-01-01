type expr = string

type stmt =
  | Raw of string
  | Decl of
      { ty : string
      ; name : string
      ; init : expr option
      }
  | Assign of expr * expr
  | Eval of expr
  | Return of expr option
  | If of expr * stmt list * stmt list
  | For of
      { init : stmt
      ; cond : expr
      ; step : expr
      ; body : stmt list
      }
  | Switch of expr * case list * stmt list
  | Block of stmt list
  | Macro of
      { name : string
      ; args : expr list
      ; body : stmt list
      } (** A call of a macro whose last argument is a block. *)

and case =
  { label : expr
  ; body : stmt list
  }

type param =
  { ty : string
  ; name : string
  }

type func =
  { attrs : string list
  ; ret : string
  ; name : string
  ; params : param list
  ; body : stmt list
  }

type item =
  | Func of func
  | Table of
      { decl : string
      ; entries : expr list
      }
  | Text of string

val string : string -> expr
val identifier : string -> string
val call : string -> expr list -> expr
val int : int -> expr
val int_literal : int -> expr
val decl : ?init:expr -> string -> string -> stmt
val print_stmts : ?depth:int -> stmt list -> string
val print_func : func -> string
val print : item list -> string
