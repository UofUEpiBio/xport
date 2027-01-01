val to_string : Value.t -> string
val to_string_pretty : ?width:int -> Value.t -> string
val of_string : string -> (Value.t, string) result
val float_to_string : float -> string
