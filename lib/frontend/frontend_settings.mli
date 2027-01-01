type Settings.payload +=
  | Rules of Gad.Config.Rule.body list
  | Instantiations of Gad.Config.Instantiation.body list

val section : Settings.section
val to_config : Settings.t -> (Gad.Config.Graph.t, string) result
