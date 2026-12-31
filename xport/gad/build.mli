type ty =
  | Unit
  | Scalar of Gad_schema.dtype
  | Str
  | Enum of string * (string * int) list (** name, enumerators *)
  | Struct of string * (string * ty) list (** name, fields *)
  | Handle of string (** a class of this name (declared in [classes]) *)
  | Optional of ty
  | Pointer of ty * Gad_schema.indirection (** a pointer or reference at any nesting level *)
  | Variant of ty list
  | Tuple of ty list
  | Callback of ty * ty list (** the result and the parameters of a callable *)
  | Inout of ty (** an argument of a callback that the callback writes *)

type access =
  { own : Gad_schema.ownership
  ; writable : bool
  ; nullable : bool
  }

val by_value : access

type param =
  { name : string
  ; ty : ty
  ; access : access
  ; dir : Gad_schema.direction
  ; invocation : Gad_schema.invocation option
  }

val param
  :  ?access:access
  -> ?dir:Gad_schema.direction
  -> ?invocation:Gad_schema.invocation
  -> string
  -> ty
  -> param

type fn =
  { name : string
  ; scope : string list
  ; export_symbol : string
  ; params : param list (** without the receiver of a member function *)
  ; ret : ty
  ; ret_access : access
  ; throws : string list
  }

val fn : ?scope:string list -> ?ret:ty -> ?throws:string list -> string -> param list -> fn

type cls =
  { cname : string
  ; cscope : string list
  ; copyable : bool
  ; ctors : fn list
  ; methods : (fn * bool) list (** the method and whether it is const *)
  ; accessors : (fn * [ `Getter | `Setter ]) list
  }

val cls : ?scope:string list -> ?copyable:bool -> string -> cls

type api =
  { classes : cls list
  ; functions : fn list
  }

val api : library:string -> ?classes:cls list -> fn list -> (Gad_schema.Graph.t, string list) result
