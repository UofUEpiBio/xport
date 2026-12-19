open Gad

type part =
  { label : string
  ; var : string
  ; use : type_use
  ; is_result : bool
  }

type parent =
  | Receiver
  | Argument of int
  | Nothing

let release_var = "release"
let error_var = "err"

let has_receiver f =
  match Function.kind f with
  | Free | Ctor _ | ToValue _ | FromValue _ -> false
  | Dtor _ | Method _ | Getter _ | Setter _ | ToValueMethod _ -> true
;;

let is_handle ty =
  match Kinds.kind ty with
  | Handle _ -> true
  | _ -> false
;;

let is_callback ty =
  match Kinds.kind ty with
  | Callback _ -> true
  | _ -> false
;;

let is_unit ty =
  match Kinds.kind ty with
  | Unit -> true
  | _ -> false
;;

let has_holder ty = is_handle ty || is_callback ty

let needs_release ty =
  match Kinds.kind ty with
  | String | Struct _ | Optional _ | Variant _ | Tuple _ | Array _ | Accessor _ -> true
  | Unit | Scalar _ | Enum _ | Handle _ | Callback _ | Pointer _ -> false
;;

let indexed f = List.mapi (fun i (p : param) -> i, p) (Function.params f)
let takes_input (p : param) = p.dir <> Out
let gives_output (p : param) = p.dir <> In
let inputs f = List.filter (fun (_, p) -> takes_input p) (indexed f)
let input_var i = Printf.sprintf "v%d" i

let parts f =
  let ret = Function.ret f in
  let result =
    if is_unit ret.ty
    then []
    else [ { label = "result"; var = "out"; use = ret; is_result = true } ]
  in
  result
  @ List.filter_map
      (fun (i, (p : param)) ->
         if gives_output p
         then Some { label = p.name; var = Printf.sprintf "out%d" i; use = p.ty; is_result = false }
         else None)
      (indexed f)
;;

let has_outputs f = List.exists (fun (_, p) -> gives_output p) (indexed f)
let boxed f = List.exists (fun part -> needs_release part.use.ty) (parts f)

let parent f =
  match (Function.ret f).access.own with
  | Borrowed Self -> Receiver
  | Borrowed (Param n) -> Argument n
  | Owned | Shared | Weak | Borrowed (Static | Unknown) -> Nothing
;;

let borrows_collection (use : type_use) =
  Kinds.handle_collection use.ty <> None
  &&
  match use.access.own with
  | Borrowed (Self | Param _) -> true
  | _ -> false
;;

let export_call f =
  let args =
    List.filter_map (fun (i, p) -> if takes_input p then Some (input_var i) else None) (indexed f)
    @ List.map (fun part -> "&" ^ part.var) (parts f)
    @ (if boxed f then [ "&" ^ release_var ] else [])
    @ [ "&" ^ error_var ]
  in
  Printf.sprintf "%s(%s)" (Function.export_symbol f) (String.concat ", " args)
;;

type result_kind =
  | Snapshot
  | Deferred
  | Holder
  | Assembled

type result_plan =
  { kind : result_kind
  ; callbacks : int
  ; handle : Class.t option
  ; callback_result : bool
  ; holder : bool
  }

let result_plan ~snapshot f =
  let ret = Function.ret f in
  let handle =
    match Kinds.kind ret.ty with
    | Handle c -> Some c
    | _ -> None
  in
  let callback_result = is_callback ret.ty in
  let holder = handle <> None || callback_result in
  let callbacks =
    List.length (List.filter (fun (_, (p : param)) -> is_callback p.ty.ty) (inputs f))
  in
  let kind =
    if snapshot
    then Snapshot
    else if boxed f
    then Deferred
    else if holder && not (has_outputs f)
    then Holder
    else Assembled
  in
  { kind; callbacks; handle; callback_result; holder }
;;
