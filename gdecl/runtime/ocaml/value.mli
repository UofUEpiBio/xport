(** The untyped tree under every GDecl document (plan 4.2). *)

type t =
  | Int of int64
  | Float of float
  | Bool of bool
  | Str of string
  | Bytes of string
  | Null
  | Arr of t list

val equal : t -> t -> bool
(** Structural; floats compare bitwise, so NaN equals itself. *)

val describe : t -> string
(** A short kind name used in error messages: ["int"], ["list of 3"], ... *)
