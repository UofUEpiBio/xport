module Kinds = Xport_backend_common.Kinds
module Naming = Xport_backend_common.Naming
module Select = Xport_backend_common.Select
module Operators = Xport_backend_common.Operators
module Overload = Xport_backend_common.Overload
module Names = Julia_names
module Shim = Julia_shim
module Wrappers = Julia_wrappers
module Types = Julia_types
module Target = Julia_target
module Marshal = Julia_marshal
module Profile = Julia_profile
open Gad

type output =
  { files : (string * string) list
  ; warnings : string list
  }

type options = { struct_values : bool }

let defaults = { struct_values = false }

let naming : Xport_backend_common.Naming.t =
  { flatten = Names.julia_object
  ; reserved_members = Wrappers.reserved_members
  ; reserved_by = "the Julia binding"
  }
;;

let generate
      ?(options = defaults)
      ?(runtime_path = "../../runtime/import/xport_julia.jl")
      (g : Graph.t)
  : (output, string) result
  =
  let api = Graph.root g in
  let library = Api.library api
  and export_header = Api.export_header api in
  let selected = Select.run Julia_profile.profile naming g in
  let warnings = ref (List.rev selected.warnings) in
  let claim = Naming.Claims.claim selected.claims in
  let functions = selected.functions in
  let classes = selected.classes in
  let emitted = selected.emitted in
  let qualified s = Naming.qualified (Struct.scope s) (Struct.name s) in
  let structs =
    if options.struct_values
    then
      List.filter_map
        (fun ty ->
           match Kinds.kind ty with
           | Struct s when Kinds.contains_value_handles ty ->
             warnings
             := Printf.sprintf
                  "skipped Julia struct for %s: its fields contain class handles"
                  (qualified s)
                :: !warnings;
             None
           | Struct s when Julia_profile.type_problem ty = None -> Some (s, ty)
           | _ -> None)
        (Api.types api)
    else []
  in
  let problems =
    List.filter_map
      (fun name ->
         if claim name
         then None
         else Some ("Julia struct conflicts with existing Julia name " ^ name))
      (List.map (fun (s, _) -> Names.julia_struct s) structs)
  in
  let struct_name s =
    if List.exists (fun (record, _) -> Struct.equal record s) structs
    then Some (Names.julia_struct s)
    else None
  in
  let exports =
    List.map
      (fun group -> Names.julia_function (List.hd group))
      (Overload.groups Names.julia_function functions)
    @ List.map (fun (k : Select.klass) -> Names.julia_class k.cls) classes
    @ List.map (fun (s, _) -> Names.julia_struct s) structs
  in
  if problems <> []
  then Error (String.concat "; " problems)
  else (
    let wrappers, score_types =
      Wrappers.generate ~runtime_path ~library ~functions ~classes:selected.views ~structs ~exports
    in
    let shim =
      Shim.generate
        ~library
        ~export_header
        ~types:(Api.types api)
        ~score_types
        ~functions:emitted
        ~classes:(List.map (fun (k : Select.klass) -> k.cls) classes)
        ~struct_name
    in
    Ok
      { files =
          [ "src/" ^ Names.c_identifier library ^ ".jl", wrappers
          ; "src/" ^ library ^ "_shim.c", shim
          ]
      ; warnings = List.rev !warnings
      })
;;
