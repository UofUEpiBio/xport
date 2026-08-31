(** Generic validation of a document against a schema. Returns located violations, empty when valid.
    Structural errors suppress invariant checking. *)

val check : Schema.t -> Value.t -> string list

val subst : (string * Schema.ty) list -> Schema.ty -> Schema.ty
(** Substitutes type variables (used when typing field access on parametric data). *)
