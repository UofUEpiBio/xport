open Gad_schema

type transfer =
  | Copy
  | View of { write_through : bool }

let transfer ?(stable_storage = false) (u : type_use) =
  match u.layout, Type.kind u.ty, u.access.own with
  | Some Copy, _, _ -> Copy
  | Some View, (Array _ | Accessor _), _ when stable_storage -> View { write_through = false }
  | None, (Array _ | Accessor _), (Borrowed _ | Shared | Weak) when stable_storage ->
    View { write_through = u.access.writable }
  | _ -> Copy
;;
