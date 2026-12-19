open Gad

type threads =
  | Any
  | Creating_only of string

type value_class =
  { id : string
  ; description : string
  }

type t =
  { name : string
  ; preserves_aliasing : bool
  ; observes_retained_writes : bool
  ; null_buffers : bool
  ; nested_handles : bool
  ; nested_callbacks : bool
  ; callback_threads : threads
  ; value_class : Type.t -> value_class option
  }

let variant_problem t alternatives =
  let classes = List.map (fun ty -> ty, t.value_class ty) alternatives in
  match List.find_opt (fun (_, c) -> c = None) classes with
  | Some (ty, _) ->
    Some
      (Printf.sprintf
         "a variant alternative of kind %s cannot be told apart in %s"
         (Type.display ty)
         t.name)
  | None ->
    let rec clash = function
      | [] -> None
      | (ty, Some c) :: rest ->
        (match List.find_opt (fun (_, c') -> Option.map (fun c -> c.id) c' = Some c.id) rest with
         | Some (ty', _) ->
           Some
             (Printf.sprintf
                "variant alternatives %s and %s are both %s in %s, so a value cannot choose"
                (Type.display ty)
                (Type.display ty')
                c.description
                t.name)
         | None -> clash rest)
      | (_, None) :: rest -> clash rest
    in
    clash classes
;;

let pointer_problem t (i : indirection) =
  if i.aliasing = Identity && not t.preserves_aliasing
  then
    Some
      (Printf.sprintf
         "%s cannot preserve pointer aliasing: a write through one pointer would have to be \
          visible through the others"
         t.name)
  else if i.writable && i.lifetime <> Call && not t.observes_retained_writes
  then
    Some (Printf.sprintf "%s cannot observe a provider's later writes to retained storage" t.name)
  else if i.nullable && i.extent <> One && not t.null_buffers
  then Some (Printf.sprintf "a buffer is storage and cannot be null in %s" t.name)
  else None
;;

let callback_handle ty = List.mem (Type.c_name ty) [ "xp_callback_handle"; "xp_callback_borrowed" ]

let rec check ~nested t ty =
  let problem = check ~nested:true t in
  match Type.kind ty with
  | Pointer (inner, i) ->
    (match pointer_problem t i with
     | Some p -> Some p
     | None -> problem inner)
  | Handle _ when nested && (not t.nested_handles) && Type.c_name ty <> "xp_value_handle" ->
    Some "a handle must be a direct parameter or result"
  | Unit | Scalar _ | String | Enum _ | Handle _ -> None
  | Callback _ when nested && not t.nested_callbacks ->
    Some "a callback must be a direct parameter or result"
  | Callback (ret, args) ->
    List.find_map
      (fun ty ->
         match Type.kind ty with
         | Handle _ when callback_handle ty -> None
         | Handle _ -> Some "a callback handle needs a callback lifetime descriptor"
         | _ -> problem ty)
      (ret :: args)
  | Struct s -> List.find_map (fun (f : field) -> problem f.ty) (Struct.fields s)
  | Accessor _ when Kinds.handle_collection ty <> None ->
    if nested && not t.nested_handles
    then Some "a collection of handles must be a direct parameter or result"
    else None
  | Optional inner | Array (inner, _) | Accessor inner -> problem inner
  | Tuple ts | Variant ts -> List.find_map problem ts
;;

let type_problem t ty = check ~nested:false t ty

let bridge_problem t (p : param) =
  match Type.kind p.ty.ty, p.ty.invocation, t.callback_threads with
  | Callback _, Some { context = AnyThread; why }, Creating_only reason ->
    let source =
      match why.by with
      | Inferred -> "inferred"
      | Inline -> "annotation"
      | Config -> "config"
    in
    Some
      (Printf.sprintf
         "parameter '%s': the provider may call it from another thread (stated by %s), but %s"
         p.name
         source
         reason)
  | _ -> None
;;

let function_problem t f =
  let uses = Function.ret f :: List.map (fun (p : param) -> p.ty) (Function.params f) in
  let params = Function.params f in
  let callback_output (p : param) =
    p.dir <> In
    &&
    match Type.kind p.ty.ty with
    | Callback _ -> true
    | _ -> false
  in
  if List.exists callback_output params
  then Some "callback parameters must be inputs"
  else (
    match List.find_map (bridge_problem t) params with
    | Some problem -> Some problem
    | None ->
      (match List.find_map (fun (u : type_use) -> type_problem t u.ty) uses with
       | Some p -> Some p
       | None ->
         let names = List.map (fun (p : param) -> p.name) params in
         if List.length (List.sort_uniq compare names) <> List.length names
         then Some "two parameters have the same name"
         else None))
;;
