type transfer =
  | Copy
  | View of { write_through : bool }

val transfer : ?stable_storage:bool -> Gad_schema.type_use -> transfer
