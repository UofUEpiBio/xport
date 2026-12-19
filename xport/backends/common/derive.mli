module C = Xport_lang.C

val arg_name : (module Hooks.S) -> Gad.Type.t -> string
val ret_name : (module Hooks.S) -> Gad.Type.t -> string
val arg_call : ?fn:C.expr -> (module Hooks.S) -> Gad.Type.t -> value:C.expr -> path:C.expr -> C.expr
val ret_call : ?fn:C.expr -> (module Hooks.S) -> Gad.Type.t -> value:C.expr -> C.expr

val emit
  :  (module Hooks.S)
  -> Buffer.t
  -> leaf:(Buffer.t -> Gad.Type.t -> unit)
  -> Gad.Type.t list
  -> unit
