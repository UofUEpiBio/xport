(** Value.t as an S-expression (via sexplib). Bare atoms are numbers, [true], [false] and [null]; a
    string is [(s text)] and bytes are [(b hex)]. *)

val to_string : Value.t -> string
(** One line. *)

val to_string_pretty : ?width:int -> Value.t -> string
(** Human layout (sexplib's); [width] is accepted for compatibility and ignored. *)

val of_string : string -> (Value.t, string) result

val float_to_string : float -> string
(** Shortest of 15, 16, 17 significant digits that round-trips; always contains a ['.'] or ['e']. *)
