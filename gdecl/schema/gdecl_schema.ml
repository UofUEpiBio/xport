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

type pos = int * int

type payload =
  | Pos of ty list
  | Named of (string * ty) list

type variant =
  { v_name : string
  ; v_payload : payload
  }

type body =
  | Sum of variant list
  | Record of (string * ty) list

type data =
  { d_name : string
  ; d_params : string list
  ; d_body : body
  ; d_pos : pos
  }

type node =
  { n_name : string
  ; n_fields : (string * ty) list
  ; n_pos : pos
  ; n_acyclic : string list
  }

type t =
  { name : string
  ; datas : data list
  ; nodes : node list
  ; root : string
  }

let find_data s n = List.find_opt (fun d -> d.d_name = n) s.datas
let find_node s n = List.find_opt (fun d -> d.n_name = n) s.nodes

let node_index s n =
  let rec go i = function
    | [] -> None
    | x :: r -> if x.n_name = n then Some i else go (i + 1) r
  in
  go 0 s.nodes
;;

exception Gen_error of pos * string
