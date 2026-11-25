type seg =
  | Root of string
  | Field of string
  | Index of int

type t = seg list

let root s = [ Root s ]
let field f p = Field f :: p
let index i p = Index i :: p

let render p =
  String.concat
    ""
    (List.rev_map
       (function
         | Root s -> s
         | Field f -> "." ^ f
         | Index i -> Printf.sprintf "[%d]" i)
       p)
;;
