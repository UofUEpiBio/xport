type output =
  { gad : Gad.Graph.t
  ; gad_cbor : string
  ; files : Tar.entry list (** the export shim *)
  ; runtime : Tar.entry list (** the headers the export shim includes, besides the ABI's *)
  }

val annotation_header : string

val run
  :  ?allow_partial:bool
  -> exe:string
  -> config:Gad.Config.Graph.t
  -> unit
  -> (output, string) result
