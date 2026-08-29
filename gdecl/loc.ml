(* A source position (1-based). Equality ignores it, so ASTs compare by structure only. *)
type t = { line : int; col : int }

let none = { line = 0; col = 0 }
let equal _ _ = true

exception Error of t * string

let error loc fmt = Printf.ksprintf (fun m -> raise (Error (loc, m))) fmt
let to_string ~file l = Printf.sprintf "%s:%d:%d" file l.line l.col
