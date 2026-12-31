(* An R script that repeats a trace through the public bindings and checks what comes back. The bindings
   have to be loaded before it runs. Raises [Trace_tree.Invalid] for what R cannot replay. *)
val generate : Gad.Graph.t -> Trace_tree.t -> string
