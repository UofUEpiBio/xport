let files names =
  let names = List.sort_uniq compare names in
  match List.find_opt (fun n -> not (List.mem_assoc n Runtime_files.all)) names with
  | Some n -> Error (Printf.sprintf "no runtime file %s" n)
  | None ->
    Ok (List.map (fun n -> { Tar.path = n; contents = List.assoc n Runtime_files.all }) names)
;;
