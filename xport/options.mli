type value =
  | Str of string
  | Flag of bool
  | List of string list
  | Rules of Gad.Config.Rule.body list
  | Instantiations of Gad.Config.Instantiation.body list

type source =
  | Default
  | Config of string
  | Cli

type kind =
  | String
  | Path (** a file or directory; made absolute *)
  | Exe (** a program: made absolute only if it contains a `/`, else looked up on PATH *)
  | Bool
  | Enum of string list
  | Strings
  | Paths
  | Template_tables
  | Rule_tables

type key =
  { name : string
  ; kind : kind
  ; default : value option
  ; doc : string
  }

val registry : key list

type t

type config_source =
  { file : string
  ; text : string
  }

val resolve : cwd:string -> ?config:config_source -> set:string list -> unit -> (t, string) result
val resolve_file : cwd:string -> ?config:string -> set:string list -> unit -> (t, string) result
val string : t -> string -> string
val string_opt : t -> string -> string option
val bool : t -> string -> bool
val strings : t -> string -> string list
val to_config : t -> (Gad.Config.Graph.t, string) result
val describe : t -> string
val to_toml : t -> string
val help : unit -> string
