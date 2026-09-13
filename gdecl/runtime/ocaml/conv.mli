exception Error of Path.t * string
exception Many of string list

val fail : Path.t -> ('a, unit, string, 'b) format4 -> 'a
val int : Path.t -> Value.t -> int
val float : Path.t -> Value.t -> float
val bool : Path.t -> Value.t -> bool
val string : Path.t -> Value.t -> string
val bytes : Path.t -> Value.t -> string
val list : (Path.t -> Value.t -> 'a) -> Path.t -> Value.t -> 'a list
val option : (Path.t -> Value.t -> 'a) -> Path.t -> Value.t -> 'a option
val items : what:string -> Path.t -> int -> Value.t -> Value.t list
val variant : name:string -> count:int -> Path.t -> Value.t -> int * Value.t list
val arity : ctor:string -> expected:int -> Path.t -> Value.t list -> Value.t list
val node : fields:int -> Path.t -> Value.t -> Value.t list
val node_tag : count:int -> int -> Value.t -> int
val node_ref : tags:int array -> names:string array -> expected:int -> Path.t -> Value.t -> int
val document : schema:string -> Value.t -> Value.t * Value.t array
