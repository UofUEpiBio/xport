open R_names
open Gad

let is_handle ty =
  match R_kind.kind ty with
  | Handle _ -> true
  | _ -> false
;;

let handle_class ty =
  match R_kind.kind ty with
  | Handle c -> Some c
  | _ -> None
;;

let r6_reserved =
  [ "initialize"
  ; "clone"
  ; "release"
  ; ".ptr"
  ; ".xp_bases"
  ; "self"
  ; "private"
  ; "super"
  ; ".__enclos_env__"
  ]
;;

let rec transform_handles ~input ty value =
  let transform = transform_handles ~input in
  let mapper t =
    match transform t "x" with
    | Some expr -> "function(x) " ^ expr
    | None -> "NULL"
  in
  let mapped_members members =
    Some (Printf.sprintf ".xp_map_members(%s, list(%s))" value (String.concat ", " members))
  in
  if not (R_kind.contains_value_handles ty)
  then None
  else (
    match R_kind.kind ty with
    | Handle cls ->
      Some
        (if input
         then ".xp_ptr(" ^ value ^ ")"
         else Printf.sprintf ".xp_wrap(%s, %s)" (r_code (r_class cls)) value)
    | Array (inner, _) | Accessor inner ->
      Some (Printf.sprintf "lapply(%s, %s)" value (mapper inner))
    | Optional inner -> Some (Printf.sprintf ".xp_map_optional(%s, %s)" value (mapper inner))
    | Struct s ->
      mapped_members
        (List.map (fun (f : field) -> r_code f.name ^ " = " ^ mapper f.ty) (Struct.fields s))
    | Tuple ts -> mapped_members (List.map mapper ts)
    | Variant ts ->
      Some
        (Printf.sprintf
           ".xp_map_variant(%s, list(%s))"
           value
           (String.concat ", " (List.map mapper ts)))
    | Unit | Scalar _ | String | Enum _ | Pointer _ | Callback _ -> None)
;;

let callback_value ~input ty value =
  let ty = Option.value ~default:ty (R_kind.callback_inout ty) in
  match handle_class ty with
  | Some cls ->
    Some
      (if input
       then ".xp_ptr(" ^ value ^ ")"
       else Printf.sprintf ".xp_wrap(%s, %s)" (r_code (r_class cls)) value)
  | None -> transform_handles ~input ty value
;;

let as_mapper = function
  | None -> "NULL"
  | Some expr -> "function(x) " ^ expr
;;

let callback_arguments ~input args =
  let mappings = List.map (fun ty -> callback_value ~input ty "x") args in
  if List.for_all Option.is_none mappings
  then None
  else
    Some
      (Printf.sprintf
         ".xp_map_members(x, list(%s))"
         (String.concat ", " (List.map as_mapper mappings)))
;;

let callback_result ~input ret args =
  let result = callback_value ~input ret "x" in
  let updates =
    List.mapi
      (fun i ty ->
         Option.map (fun child -> i, callback_value ~input child "x") (R_kind.callback_inout ty))
      args
    |> List.filter_map Fun.id
  in
  match updates with
  | [] -> result
  | updates ->
    let fields =
      Option.to_list (Option.map (fun expr -> "result = " ^ as_mapper (Some expr)) result)
      @ List.filter_map
          (fun (i, mapping) ->
             Option.map
               (fun expr -> Printf.sprintf "arg%d = %s" (i + 1) (as_mapper (Some expr)))
               mapping)
          updates
    in
    if fields = []
    then None
    else Some (Printf.sprintf ".xp_map_members(x, list(%s))" (String.concat ", " fields))
;;

let argument (p : param) =
  let arg = r_code p.name in
  match R_kind.kind p.ty.ty with
  | Handle _ -> ".xp_ptr(" ^ arg ^ ")"
  | Accessor _ when R_kind.handle_collection p.ty.ty <> None ->
    Printf.sprintf "lapply(%s, .xp_ptr)" arg
  | Callback (ret, args) ->
    let arguments = callback_arguments ~input:false args in
    let result = callback_result ~input:true ret args in
    (match arguments, result with
     | None, None -> arg
     | _ ->
       Printf.sprintf ".xp_wrap_callback(%s, %s, %s)" arg (as_mapper arguments) (as_mapper result))
  | _ -> Option.value ~default:arg (transform_handles ~input:true p.ty.ty arg)
;;

let formals_of f =
  let params = Function.params f in
  let params = if R_glue.has_receiver f then List.tl params else params in
  List.filter R_glue.takes_input params
;;

let indent prefix text =
  String.split_on_char '\n' text |> List.map (( ^ ) prefix) |> String.concat "\n"
;;

let block prefix lines = String.concat "" (List.map (fun line -> indent prefix line ^ "\n") lines)

let multiline_call name = function
  | [] -> name ^ "()"
  | args -> name ^ "(\n" ^ indent "  " (String.concat ",\n" args) ^ "\n)"
;;

let call ~library f =
  let receiver = if R_glue.has_receiver f then [ "self$.ptr" ] else [] in
  let args = receiver @ List.map argument (formals_of f) @ [ "PACKAGE = " ^ r_string library ] in
  let args = r_string (c_function f) :: args in
  let compact = ".Call(" ^ String.concat ", " args ^ ")" in
  if String.length compact <= 90 then compact else multiline_call ".Call" args
;;

let body ~library f =
  let c = call ~library f in
  let ret = Function.ret f in
  let wrap_collection cls value =
    Printf.sprintf "lapply(%s, function(x) .xp_wrap(%s, x))" value (r_code (r_class cls))
  in
  let output_collections =
    List.filter_map
      (fun (p : param) ->
         if R_glue.gives_output p
         then (
           let target = "res[[" ^ r_string p.name ^ "]]" in
           let mapped =
             match R_kind.handle_collection p.ty.ty with
             | Some cls -> Some (wrap_collection cls target)
             | None -> transform_handles ~input:false p.ty.ty target
           in
           Option.map (fun expr -> target ^ " <- " ^ expr) mapped)
         else None)
      (Function.params f)
  in
  let results mapping = [ "res <- " ^ c ] @ mapping @ output_collections @ [ "res" ] in
  match R_kind.kind ret.ty with
  | Accessor _ when R_kind.handle_collection ret.ty <> None ->
    let cls = Option.get (R_kind.handle_collection ret.ty) in
    let wrap = wrap_collection cls in
    if R_glue.has_outputs f then results [ "res$result <- " ^ wrap "res$result" ] else [ wrap c ]
  | Callback (result, args) ->
    let wrap value =
      let named label = function
        | None -> ""
        | Some expr -> ", " ^ label ^ " = " ^ as_mapper (Some expr)
      in
      let arguments = named "map_arguments" (callback_arguments ~input:true args) in
      let result = named "map_result" (callback_result ~input:false result args) in
      Printf.sprintf
        ".xp_callback(%s, %s, %d, %s%s%s)"
        value
        (r_string (R_types.callback_invoke ret.ty))
        (List.length args)
        (r_string library)
        arguments
        result
    in
    if R_glue.has_outputs f
    then results [ "res[\"result\"] <- list(" ^ wrap "res$result" ^ ")" ]
    else [ wrap c ]
  | _ ->
    (match R_glue.has_outputs f, handle_class ret.ty with
     | false, Some cls ->
       let cls = r_class cls in
       [ (if String.contains c '\n'
          then multiline_call ".xp_wrap" [ cls; c ]
          else [%string ".xp_wrap(%{cls}, %{c})"])
       ]
     | false, None ->
       if R_glue.is_unit ret.ty
       then [ "invisible(" ^ c ^ ")" ]
       else [ Option.value ~default:c (transform_handles ~input:false ret.ty c) ]
     | true, Some cls ->
       results [ Printf.sprintf "res[\"result\"] <- list(.xp_wrap(%s, res$result))" (r_class cls) ]
     | true, None ->
       let output =
         transform_handles ~input:false ret.ty "res$result"
         |> Option.map (fun expr -> "res$result <- " ^ expr)
         |> Option.to_list
       in
       if output = [] && output_collections = [] then [ c ] else results output)
;;

let assign_handle expr =
  match String.split_on_char '\n' expr with
  | first :: rest -> String.concat "\n" (("  self$.ptr <- " ^ first) :: List.map (( ^ ) "  ") rest)
  | [] -> assert false
;;

let scorer expr = "function(x) {\n" ^ block "  " [ expr ] ^ "}"
let formals f = String.concat ", " (List.map (fun (p : param) -> r_code p.name) (formals_of f))

let groups key members =
  let by_name = Hashtbl.create 16 in
  let order =
    List.fold_left
      (fun order f ->
         let name = key f in
         let previous = Hashtbl.find_opt by_name name in
         Hashtbl.replace by_name name (f :: Option.value ~default:[] previous);
         if Option.is_none previous then name :: order else order)
      []
      members
  in
  List.rev_map (fun name -> List.rev (Hashtbl.find by_name name)) order
;;

let scalar_score dtype =
  let open Gad.Marshal in
  let cell native code =
    let result =
      match argument native dtype with
      | Reject -> "Inf"
      | Identity -> "0"
      | Widen -> "1"
      | Check_float32 -> "if (!is.finite(x) || abs(x) <= 3.4028234663852886e38) 2 else Inf"
      | Check_int { lo; hi } | Float_to_int { lo; hi } ->
        Printf.sprintf "if (is.finite(x) && x >= %d && x <= %d && x == trunc(x)) 2 else Inf" lo hi
    in
    code ^ " = " ^ result
  in
  "if (is.object(x) || length(x) != 1L ||\n"
  ^ "    !typeof(x) %in% c(\"logical\", \"integer\", \"double\") ||\n"
  ^ "    (is.na(x) && !is.nan(x))) {\n"
  ^ "  Inf\n} else {\n"
  ^ block
      "  "
      [ multiline_call
          "switch"
          [ "typeof(x)"
          ; cell Logical "logical"
          ; cell Int32 "integer"
          ; cell Float64 "double"
          ; "Inf"
          ]
      ]
  ^ "}"
;;

let scalar_costs dtype =
  let open Gad.Marshal in
  let cost native =
    match argument native dtype with
    | Reject -> Some "Inf"
    | Identity -> Some "0"
    | Widen -> Some "1"
    | Check_float32 | Check_int _ | Float_to_int _ -> None
  in
  match cost Logical, cost Int32, cost Float64 with
  | Some l, Some i, Some d -> Some (l, i, d)
  | _ -> None
;;

let element_costs element =
  match R_kind.kind element with
  | Scalar d ->
    (match scalar_costs d with
     | Some (l, i, d) -> Printf.sprintf "c(logical = %s, integer = %s, double = %s)" l i d
     | None -> "NULL")
  | String -> "c(character = 0)"
  | _ -> "NULL"
;;

let rec sketchable ty =
  match R_kind.kind ty with
  | Scalar d -> Option.is_some (scalar_costs d)
  | String | Handle _ | Callback _ -> true
  | Optional child -> sketchable child
  | Array (element, None) | Accessor element ->
    element_costs element <> "NULL" && not (is_matrix_kind element)
  | _ -> false

and is_matrix_kind element =
  match R_kind.kind element with
  | Array _ -> true
  | _ -> false
;;

let rec score ty =
  match R_kind.kind ty with
  | Scalar d -> scalar_score d
  | String -> "if (is.character(x) && length(x) == 1L && !is.na(x)) 0 else Inf"
  | Enum e ->
    let names = List.map (fun (entry : enumerator) -> r_string entry.name) (Enum.enumerators e) in
    "if (is.character(x) && length(x) == 1L && x %in% c("
    ^ String.concat ", " names
    ^ ")) 0 else Inf"
  | Handle c -> ".xp_handle_score(x, " ^ r_string (r_class c) ^ ")"
  | Optional child ->
    let missing = if R_types.na_capable child then " || .xp_scalar_na(x)" else "" in
    "if (is.null(x)"
    ^ missing
    ^ ") {\n  0\n} else {\n"
    ^ block "  " [ "(" ^ score child ^ ") + 1" ]
    ^ "}"
  | Struct s ->
    let fields = Struct.fields s in
    let scorers =
      List.map (fun (f : field) -> r_code f.name ^ " = " ^ scorer (score f.ty)) fields
    in
    multiline_call ".xp_list_score" [ "x"; multiline_call "list" scorers ]
  | Tuple members ->
    let scorers = List.map (fun t -> scorer (score t)) members in
    multiline_call ".xp_list_score" [ "x"; multiline_call "list" scorers ]
  | Variant children when variant_problem children <> None ->
    let scorers = List.map (fun t -> scorer (score t)) children in
    multiline_call ".xp_variant_score" [ "x"; multiline_call "list" scorers ]
  | Variant children -> multiline_call "min" (List.map (fun t -> "(" ^ score t ^ ") + 1") children)
  | Array (element, extent) -> collection_score element extent
  | Accessor element -> collection_score element None
  | Callback _ -> "if (is.function(x) || is.null(x)) 0 else Inf"
  | Unit | Pointer _ -> "Inf"

and collection_score element extent =
  let kind =
    match R_kind.kind element with
    | Scalar _ -> "numeric"
    | Enum _ | String -> "character"
    | _ -> "list"
  in
  let matrix =
    match R_kind.kind element with
    | Array (inner, _) ->
      (match R_kind.kind inner with
       | Scalar _ | String | Enum _ -> true
       | _ -> false)
    | _ -> false
  in
  multiline_call
    ".xp_collection_score"
    [ "x"
    ; r_string kind
    ; (if matrix then "TRUE" else "FALSE")
    ; (match extent with
       | None -> "NULL"
       | Some n -> string_of_int n)
    ; scorer (score element)
    ; element_costs element
    ]
;;

let receiver_writable f =
  let (self : param) = List.hd (Function.params f) in
  self.ty.access.writable
;;

let same_r_inputs a b =
  let same (x : param) (y : param) =
    x.name = y.name && Type.equal x.ty.ty y.ty.ty && x.ty.access = y.ty.access
  in
  let left = formals_of a
  and right = formals_of b in
  List.length left = List.length right && List.for_all2 same left right
;;

let dispatch ?(args = "list(...)") ?(receiver = false) ~label ~body candidates =
  let candidate f =
    let scores =
      List.map
        (fun (p : param) ->
           let test = score p.ty.ty in
           scorer (if p.ty.access.nullable then "if (is.null(x)) return(0)\n" ^ test else test))
        (formals_of f)
    in
    let receiver_score =
      if not receiver
      then "0L"
      else if receiver_writable f
      then "1L"
      else if List.exists (fun other -> receiver_writable other && same_r_inputs f other) candidates
      then "-1L"
      else "0L"
    in
    let names = List.map (fun (p : param) -> r_string p.name) (formals_of f) in
    multiline_call
      "list"
      [ ("formals = " ^ if names = [] then "character()" else "c(" ^ String.concat ", " names ^ ")")
      ; "scorers = " ^ multiline_call "list" scores
      ; "receiver = " ^ receiver_score
      ]
  in
  let cacheable =
    List.for_all
      (fun f -> List.for_all (fun (p : param) -> sketchable p.ty.ty) (formals_of f))
      candidates
  in
  (* The table is built once at first call and keyed by its own text. *)
  let table =
    multiline_call
      "list"
      [ ("cacheable = " ^ if cacheable then "TRUE" else "FALSE")
      ; "candidates = " ^ multiline_call "list" (List.map candidate candidates)
      ]
  in
  let id = Digest.to_hex (Digest.string table) in
  let invoke f = Printf.sprintf "function(%s) {\n%s}" (formals f) (block "  " (body f)) in
  multiline_call
    ".xp_overload"
    ([ r_string label
     ; args
     ; ".xp_table(" ^ r_string id ^ ", function() " ^ table ^ ")"
     ; "function(i) switch(i,\n"
       ^ indent "  " (String.concat ",\n" (List.map invoke candidates))
       ^ "\n)"
     ]
     @ if receiver then [ "self$.ptr" ] else [])
;;

let function_ ~library f =
  {%string|%{r_code (r_function f)} <- function(%{formals f}) {
%{block "  " (body ~library f)}}
|}
;;

let method_ ~library f =
  {%string|    %{r_code (Function.name f)} = function(%{formals f}) {
%{block "      " (body ~library f)}    }|}
;;

let overloaded_function ~library = function
  | [ f ] -> function_ ~library f
  | f :: _ as fs ->
    let name = r_function f in
    Printf.sprintf
      "%s <- function(...) {\n%s}\n"
      (r_code name)
      (block "  " [ dispatch ~label:name ~body:(body ~library) fs ])
  | [] -> assert false
;;

let overloaded_method ~library = function
  | [ f ] -> method_ ~library f
  | f :: _ as fs ->
    let name = Function.name f in
    let receiver =
      List.exists receiver_writable fs && List.exists (fun f -> not (receiver_writable f)) fs
    in
    Printf.sprintf
      "    %s = function(...) {\n%s    }"
      (r_code name)
      (block "      " [ dispatch ~receiver ~label:name ~body:(body ~library) fs ])
  | [] -> assert false
;;

let initialize_plain ~library c ctors =
  let adopt = [ "if (!is.null(.handle)) {"; "  self$.ptr <- .handle"; "} else {" ] in
  match ctors with
  | [ ctor ] ->
    let formals = formals ctor in
    Printf.sprintf
      "    initialize = function(%s) {\n%s    }"
      (if formals = "" then ".handle = NULL" else formals ^ ", .handle = NULL")
      (block "      " (adopt @ [ assign_handle (call ~library ctor); "}" ]))
  | [] ->
    Printf.sprintf
      "    initialize = function(.handle = NULL) {\n%s    }"
      (block
         "      "
         (adopt
          @ [ Printf.sprintf
                "  stop(%s)"
                (r_string
                   (Printf.sprintf
                      "%s cannot be created from R: it has no usable constructor"
                      (r_class c)))
            ; "}"
            ]))
  | ctors ->
    Printf.sprintf
      "    initialize = function(..., .handle = NULL) {\n%s    }"
      (block
         "      "
         (adopt
          @ [ assign_handle (dispatch ~label:(r_class c) ~body:(fun f -> [ call ~library f ]) ctors)
            ; "}"
            ]))
;;

let initialize ~library c ctors =
  let normal, overrides = List.partition (fun f -> Function.name f = "new") ctors in
  match overrides with
  | [] -> initialize_plain ~library c normal
  | first :: _ ->
    let names =
      List.filter_map
        (fun (p : param) ->
           let prefix = ".override." in
           if String.starts_with ~prefix p.name
           then
             Some
               (String.sub
                  p.name
                  (String.length prefix)
                  (String.length p.name - String.length prefix))
           else None)
        (formals_of first)
    in
    let setup =
      Printf.sprintf
        "  .callbacks <- .xp_overrides(.overrides, c(%s))"
        (String.concat ", " (List.map r_string names))
    in
    let dispatch_regular = function
      | [ f ] -> Printf.sprintf "(function(%s) %s)(...)" (formals f) (call ~library f)
      | calls -> dispatch ~label:(r_class c) ~body:(fun f -> [ call ~library f ]) calls
    in
    let lines =
      [ "if (!is.null(.handle)) {"; "  self$.ptr <- .handle" ]
      @ (if normal = []
         then []
         else [ "} else if (is.null(.overrides)) {"; assign_handle (dispatch_regular normal) ])
      @ [ "} else {"
        ; setup
        ; (let args = "c(list(...), .callbacks)" in
           (* Override arguments have reserved names, so they never consume constructor positionals. *)
           let invoke f = [ call ~library f ] in
           assign_handle (dispatch ~args ~label:(r_class c) ~body:invoke overrides))
        ; "}"
        ]
    in
    Printf.sprintf
      "    initialize = function(..., .handle = NULL, .overrides = NULL) {\n%s    }"
      (block "      " lines)
;;

let release_method ~library c =
  {%string|    release = function() {
      invisible(.Call(%{r_string (c_function (Class.release c))}, self$.ptr, PACKAGE = %{r_string library}))
    }|}
;;

let active_binding ~library getter setter =
  let name = Function.name getter in
  let read = body ~library getter in
  let write =
    match setter with
    | Some s -> body ~library s @ [ "invisible(self)" ]
    | None -> [ Printf.sprintf "stop(%s)" (r_string (name ^ " is read-only")) ]
  in
  {%string|    %{r_code name} = function(value) {
      if (missing(value)) {
%{block "        " read}      } else {
%{block "        " write}      }
    }|}
;;

let base_distances c =
  let distances = Hashtbl.create 8 in
  let pending = Queue.create () in
  Queue.add (c, 0) pending;
  while not (Queue.is_empty pending) do
    let cls, distance = Queue.take pending in
    let key = Class.node_id cls in
    if not (Hashtbl.mem distances key)
    then (
      Hashtbl.add distances key distance;
      List.iter (fun base -> Queue.add (base, distance + 1) pending) (Class.bases cls))
  done;
  List.map
    (fun target ->
       let distance = Hashtbl.find_opt distances (Class.node_id target) in
       r_class target, Option.value distance ~default:(Hashtbl.length distances + 1))
    (Class.upcasts c)
;;

let class_ ~library c ~ctors ~methods ~accessors =
  let getters =
    List.filter
      (fun f ->
         match Function.kind f with
         | Getter _ -> true
         | _ -> false)
      accessors
  in
  let setter_of g =
    List.find_opt
      (fun f ->
         (match Function.kind f with
          | Setter _ -> true
          | _ -> false)
         && Function.name f = Function.name g)
      accessors
  in
  let bases =
    match base_distances c with
    | [] -> []
    | basenames ->
      [ "    .xp_bases = c("
        ^ String.concat
            ", "
            (List.map
               (fun (name, distance) -> Printf.sprintf "%s = %dL" (r_code name) distance)
               basenames)
        ^ ")"
      ]
  in
  let public =
    ("    .ptr = NULL" :: bases)
    @ (initialize ~library c ctors
       :: List.map (overloaded_method ~library) (groups Function.name methods))
    @ [ release_method ~library c ]
  in
  let active = List.map (fun g -> active_binding ~library g (setter_of g)) getters in
  let public_members = String.concat ",\n" public in
  let active_members =
    match active with
    | [] -> ""
    | members ->
      {%string|,
  active = list(
%{String.concat ",\n" members}
  )|}
  in
  {%string|%{r_code (r_class c)} <- R6::R6Class(%{r_string (r_class c)},
  public = list(
%{public_members}
  )%{active_members}
)
|}
;;

let operators methods =
  let from_method f =
    let source = (Function.origin f).source_name in
    let unary = formals_of f = [] in
    if not (String.starts_with ~prefix:"operator" source)
    then None
    else (
      let op = String.sub source 8 (String.length source - 8) in
      match op, List.length (formals_of f) with
      | ("+" | "-" | "!"), 0 -> Some (op, unary, Function.name f)
      | ("+" | "-" | "*" | "/" | "%" | "==" | "!=" | "<" | "<=" | ">" | ">="), 1 ->
        Some ((if op = "%" then "%%" else op), unary, Function.name f)
      | _ -> None)
  in
  List.sort_uniq compare (List.filter_map from_method methods)
;;

let ops (c, _, methods, _) =
  match operators methods with
  | [] -> None
  | entries ->
    let cls = r_class c in
    let branch (op, unary, method_) =
      Printf.sprintf
        "if (.Generic == %s && %smissing(e2)) return(e1$%s(%s))"
        (r_string op)
        (if unary then "" else "!")
        (r_code method_)
        (if unary then "" else "e2")
    in
    Some
      (Printf.sprintf
         "%s <- function(e1, e2) {\n%s}\n"
         (r_code ("Ops." ^ cls))
         (block
            "  "
            ([ "if (!inherits(e1, " ^ r_string cls ^ ")) return(NextMethod())" ]
             @ List.map branch entries
             @ [ "NextMethod()" ])))
;;

let struct_ ~library (s, ty) =
  let fields = Struct.fields s in
  let names = List.map (fun (f : field) -> r_code f.name) fields in
  let formals = String.concat ", " names in
  let named_fields = String.concat ", " (List.map (fun name -> name ^ " = " ^ name) names) in
  let routine = r_string (R_types.struct_constructor ty) in
  {%string|%{r_code (r_struct s)} <- function(%{formals}) {
  .Call(%{routine}, base::list(%{named_fields}), PACKAGE = %{r_string library})
}
|}
;;

let print_struct ~library s =
  {%string|%{r_code ("print." ^ s3_class ~library s)} <- function(x, ...) {
  base::cat(%{r_string ("<" ^ s3_class ~library s ^ ">\n")})
  base::print.default(base::unclass(x), ...)
  base::invisible(x)
}
|}
;;

let generate ~library ~functions ~classes ~structs ~print_structs =
  "# Generated by xport, do not edit.\n\n"
  ^ String.concat
      "\n"
      (List.map (overloaded_function ~library) (groups r_function functions)
       @ List.map
           (fun (c, ctors, methods, accessors) -> class_ ~library c ~ctors ~methods ~accessors)
           classes
       @ List.filter_map ops classes
       @ List.map (struct_ ~library) structs
       @ List.map (print_struct ~library) print_structs)
;;
