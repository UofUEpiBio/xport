type payload = ..

type codec =
  { parse : source:string -> Toml.Types.table list -> (payload, string) result
  ; print : payload -> (string * string) list list (** each table's fields, values as TOML *)
  }

type value =
  | Str of string
  | Flag of bool
  | List of string list
  | Tables of codec * payload

type kind =
  | String
  | Path (** a file or directory; made absolute *)
  | Exe (** a program: made absolute only if it contains a `/`, else looked up on PATH *)
  | Bool
  | Enum of string list
  | Strings
  | Paths
  | Table_array of codec

type key =
  { name : string
  ; kind : kind
  ; default : value option
  ; doc : string
  }

type t

type section =
  { keys : key list
  ; check : t -> (t, string) result
  }

type config_source =
  { file : string
  ; text : string
  }

val key : ?default:value -> string -> kind -> string -> key

val resolve
  :  sections:section list
  -> cwd:string
  -> ?config:config_source
  -> set:string list
  -> unit
  -> (t, string) result

val resolve_file
  :  sections:section list
  -> cwd:string
  -> ?config:string
  -> set:string list
  -> unit
  -> (t, string) result

val mem : t -> string -> bool
val set_default : t -> string -> value -> t
val string : t -> string -> string
val string_opt : t -> string -> string option
val bool : t -> string -> bool
val strings : t -> string -> string list
val tables : t -> string -> payload option
val toml_string : string -> string
val inline_table : (string * string) list -> string
val describe : t -> string
val to_toml : t -> string
val help : sections:section list -> string
