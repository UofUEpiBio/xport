open Gad

type t =
  { flatten : string list -> string -> string
  ; reserved_members : string list
  ; reserved_by : string
  }

let qualified scope name = String.concat "::" (scope @ [ name ])
let function_label f = qualified (Function.scope f) (Function.name f)

let member_problem t ~taken f =
  let name = Function.name f in
  if List.mem name t.reserved_members
  then Some (Printf.sprintf "%s is a name %s reserves" name t.reserved_by)
  else if List.mem name taken
  then Some (Printf.sprintf "two members of the class are called %s" name)
  else None
;;

module Claims = struct
  type t = (string, unit) Hashtbl.t

  let create () = Hashtbl.create 16

  let claim t name =
    if Hashtbl.mem t name
    then false
    else (
      Hashtbl.add t name ();
      true)
  ;;
end
