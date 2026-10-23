type output =
  { gad : Gad.Graph.t
  ; gad_cbor : string
  ; files : Tar.entry list
  }

val run
  :  ?allow_partial:bool
  -> exe:string
  -> config:Gad.Config.Graph.t
  -> unit
  -> (output, string) result
