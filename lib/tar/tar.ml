type entry =
  { path : string
  ; contents : string
  }

let block = 512

let check_path path =
  let components = String.split_on_char '/' path in
  if path = ""
  then Error "empty path in the archive"
  else if path.[0] = '/'
  then Error (Printf.sprintf "%s: absolute path" path)
  else if List.exists (fun c -> c = "" || c = "." || c = "..") components
  then Error (Printf.sprintf "%s: a path component is empty, `.` or `..`" path)
  else if String.contains path '\\'
  then Error (Printf.sprintf "%s: backslash in path" path)
  else Ok ()
;;

(* ustar: a name of up to 100 bytes, or up to 155 bytes of prefix and 100 of name, split at a `/`. *)
let split_name path =
  if String.length path <= 100
  then Some ("", path)
  else (
    let rec try_from i =
      match String.index_from_opt path i '/' with
      | None -> None
      | Some j ->
        let prefix = String.sub path 0 j
        and name = String.sub path (j + 1) (String.length path - j - 1) in
        if String.length prefix <= 155 && String.length name <= 100
        then Some (prefix, name)
        else try_from (j + 1)
    in
    try_from 0)
;;

let octal width n = Printf.sprintf "%0*o" (width - 1) n ^ "\000"

let header ?(typeflag = '0') ~prefix ~name ~size () =
  let h = Bytes.make block '\000' in
  let put off s = Bytes.blit_string s 0 h off (String.length s) in
  put 0 name;
  put 100 (octal 8 0o644);
  put 108 (octal 8 0);
  put 116 (octal 8 0);
  put 124 (octal 12 size);
  put 136 (octal 12 0);
  put 148 "        ";
  Bytes.set h 156 typeflag;
  put 257 "ustar\000";
  put 263 "00";
  put 345 prefix;
  let sum = ref 0 in
  Bytes.iter (fun c -> sum := !sum + Char.code c) h;
  put 148 (Printf.sprintf "%06o\000 " !sum);
  Bytes.to_string h
;;

let pax_record key value =
  let body = Printf.sprintf " %s=%s\n" key value in
  let rec fix len =
    let total = String.length (string_of_int len) + String.length body in
    if total = len then len else fix total
  in
  string_of_int (fix (String.length body + 1)) ^ body
;;

let write entries =
  let sorted = List.sort (fun a b -> compare a.path b.path) entries in
  let rec dup = function
    | a :: (b :: _ as rest) -> if a.path = b.path then Some a.path else dup rest
    | _ -> None
  in
  match dup sorted with
  | Some p -> Error (Printf.sprintf "%s: appears twice in the archive" p)
  | None ->
    let b = Buffer.create 4096 in
    let add e =
      let add_body data =
        Buffer.add_string b data;
        Buffer.add_string
          b
          (String.make ((block - (String.length data mod block)) mod block) '\000')
      in
      match check_path e.path with
      | Error _ as err -> err
      | Ok () ->
        let prefix, name =
          match split_name e.path with
          | Some split -> split
          | None ->
            (* too long for ustar: a pax extended header carries the path, the real header a stand-in *)
            let records = pax_record "path" e.path in
            Buffer.add_string
              b
              (header
                 ~typeflag:'x'
                 ~prefix:""
                 ~name:"PaxHeaders/long"
                 ~size:(String.length records)
                 ());
            add_body records;
            "", String.sub e.path 0 100
        in
        Buffer.add_string b (header ~prefix ~name ~size:(String.length e.contents) ());
        add_body e.contents;
        Ok ()
    in
    let rec all = function
      | [] -> Ok ()
      | e :: rest ->
        (match add e with
         | Ok () -> all rest
         | Error _ as err -> err)
    in
    (match all sorted with
     | Error e -> Error e
     | Ok () ->
       Buffer.add_string b (String.make (2 * block) '\000');
       Ok (Buffer.contents b))
;;

let cstring s =
  match String.index_opt s '\000' with
  | Some i -> String.sub s 0 i
  | None -> s
;;

let parse_octal field =
  let s = String.trim (cstring field) in
  if s = "" then Some 0 else int_of_string_opt ("0o" ^ s)
;;

let pax_path records =
  let rec go i =
    if i >= String.length records
    then None
    else (
      match String.index_from_opt records i ' ' with
      | None -> None
      | Some sp ->
        (match int_of_string_opt (String.sub records i (sp - i)) with
         | None -> None
         | Some n ->
           let record = String.sub records (sp + 1) (i + n - sp - 2) in
           if String.starts_with ~prefix:"path=" record
           then Some (String.sub record 5 (String.length record - 5))
           else go (i + n)))
  in
  go 0
;;

let read data =
  let len = String.length data in
  let is_zero off = String.for_all (fun c -> c = '\000') (String.sub data off block) in
  let rec go ?pending off acc =
    if off + block > len
    then Error "truncated archive"
    else if is_zero off
    then Ok (List.rev acc)
    else (
      let h = String.sub data off block in
      let field o n = String.sub h o n in
      match parse_octal (field 124 12), parse_octal (field 148 8) with
      | None, _ | _, None -> Error "bad number in a tar header"
      | Some size, Some stored ->
        let sum = ref 0 in
        String.iteri (fun i c -> sum := !sum + if i >= 148 && i < 156 then 32 else Char.code c) h;
        if !sum <> stored
        then Error "tar header checksum mismatch"
        else (
          let name =
            match pending, cstring (field 345 155) with
            | Some long, _ -> long
            | None, "" -> cstring (field 0 100)
            | None, p -> p ^ "/" ^ cstring (field 0 100)
          in
          let body_off = off + block in
          let next = body_off + ((size + block - 1) / block * block) in
          if body_off + size > len
          then Error (Printf.sprintf "%s: truncated archive" name)
          else (
            match h.[156] with
            | '0' | '\000' ->
              go next ({ path = name; contents = String.sub data body_off size } :: acc)
            | 'x' ->
              (match pax_path (String.sub data body_off size) with
               | Some long -> go ~pending:long next acc
               | None -> Error "a pax header without a path record")
            | '5' -> go next acc
            | c -> Error (Printf.sprintf "%s: unsupported tar entry type %C" name c))))
  in
  go 0 []
;;

let prefix dir entries =
  if dir = "" then entries else List.map (fun e -> { e with path = dir ^ "/" ^ e.path }) entries
;;

let mux groups =
  let entries = List.concat_map (fun (dir, es) -> prefix dir es) groups in
  let sorted = List.sort (fun a b -> compare a.path b.path) entries in
  let rec dup = function
    | a :: (b :: _ as rest) -> if a.path = b.path then Some a.path else dup rest
    | _ -> None
  in
  match dup sorted with
  | Some p -> Error (Printf.sprintf "path collision: %s is produced twice" p)
  | None -> Ok sorted
;;

let select files names =
  let names = List.sort_uniq compare names in
  match List.find_opt (fun n -> not (List.mem_assoc n files)) names with
  | Some n -> Error (Printf.sprintf "no runtime file %s" n)
  | None -> Ok (List.map (fun n -> { path = n; contents = List.assoc n files }) names)
;;
