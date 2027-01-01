(* A trace read against its GAD: records grouped into calls, and values given their types. *)

type value =
  | Bool of bool
  | Int of Gad.dtype * int64
  | Float of float
  | Text of string
  | Handle of int (* 0 is null *)
  | Function of int (* 0 is null *)
  | View of int
  | Inout of int * value
  | Absent of Gad.Type.t
  | Struct of (string * value) list
  | Tuple of value list
  | Variant of int * value
  | List of Gad.Type.t * value list
  | Tensor of Gad.dtype * int list * value list (* row-major *)

type failure =
  { kind : int
  ; type_name : string
  ; message : string
  }

type outcome =
  | Returned of value list
  | Failed of failure

type event =
  | Call of call
  | Invoke of invoke
  | Retain of
      { handle : int
      ; retained : int
      }
  | Release of int

and call =
  { seq : int
  ; func : Gad.Function.t
  ; receiver : int option
  ; args : value list
  ; events : event list
  ; outcome : outcome
  }

and invoke =
  { seq : int
  ; callee : int
  ; ret : Gad.Type.t
  ; params : Gad.Type.t list
  ; args : value list
  ; events : event list
  ; outcome : outcome
  }

(* What the library read of a view, or was handed for it. *)
type collection =
  { element : Gad.Type.t
  ; size : int option
  ; items : (int * value) list
  ; written : value option
  ; refused : bool (* the library rejected what was written *)
  }

type t =
  { library : string
  ; events : event list
  ; from_library : int -> bool
  ; invocations : (int * invoke list) list (* of each function the consumer passed in *)
  ; collection : int -> collection
  }

exception Invalid of string

(* Raises [Invalid] if the trace was not recorded from this GAD or cannot be followed. *)
val read : Gad.Graph.t -> gad_hash:string -> Tracefile.record list -> t
