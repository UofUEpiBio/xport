module Kinds = Xport_backend_common.Kinds
module Overload = Xport_backend_common.Overload
module Operators = Xport_backend_common.Operators
module Select = Xport_backend_common.Select
module Plan = Xport_backend_common.Call_plan
module J = Lang.Julia
open Julia_names
open Gad

let reserved_members = [ "ptr"; "release"; "self" ]

let is_handle ty =
  match Kinds.kind ty with
  | Handle _ -> true
  | _ -> false
;;

let handle_class ty =
  match Kinds.kind ty with
  | Handle c -> Some c
  | _ -> None
;;

let id name = J.Id name
let nothing = J.Lit "nothing"
let x = id "x"
let runtime name = J.Dot (id "XportRuntime", name)
let runtime_call name args = J.Call (runtime name, List.map J.arg args)
let base_call name args = J.Call (J.Raw ("Base." ^ name), List.map J.arg args)
let lambda formals body = J.Lambda (formals, body)
let self_ptr = J.Call (J.Raw "Core.getfield", [ J.arg (id "self"); J.arg (J.Sym "ptr") ])
let return value = J.Unary ("return ", value)

let native_call symbol args =
  let types = J.Tuple (List.map (fun _ -> id "Any") args) in
  J.Call
    ( id "ccall"
    , J.arg (J.Tuple [ J.Sym symbol; id "_lib" ])
      :: J.arg (id "Any")
      :: J.arg types
      :: List.map J.arg args )
;;

let rec transform_handles ~input ty value =
  let mapper t =
    match transform_handles ~input t x with
    | Some expr -> lambda [ "x" ] [ expr ]
    | None -> nothing
  in
  let members mappers = runtime_call "map_members" [ value; mappers ] in
  if not (Kinds.contains_value_handles ty)
  then None
  else (
    match Kinds.kind ty with
    | Handle cls ->
      Some
        (if input
         then runtime_call "unwrap" [ value ]
         else runtime_call "wrap_handle" [ id (julia_class cls); value ])
    | Array (inner, _) | Accessor inner -> Some (base_call "map" [ mapper inner; value ])
    | Optional inner -> Some (runtime_call "map_optional" [ value; mapper inner ])
    | Struct s ->
      Some
        (members
           (J.Tuple
              (List.map (fun (f : field) -> J.Assign (id f.name, mapper f.ty)) (Struct.fields s))))
    | Tuple ts -> Some (members (J.Tuple (List.map mapper ts)))
    | Variant ts -> Some (runtime_call "map_variant" [ value; J.Tuple (List.map mapper ts) ])
    | Unit | Scalar _ | String | Enum _ | Pointer _ | Callback _ -> None)
;;

let callback_value ~input ty value =
  let ty = Option.value ~default:ty (Kinds.callback_inout ty) in
  match handle_class ty with
  | Some cls ->
    Some
      (if input
       then runtime_call "unwrap" [ value ]
       else runtime_call "wrap_handle" [ id (julia_class cls); value ])
  | None -> transform_handles ~input ty value
;;

let as_mapper = function
  | None -> nothing
  | Some expr -> lambda [ "x" ] [ expr ]
;;

let callback_arguments ~input args =
  let mappings = List.map (fun ty -> callback_value ~input ty x) args in
  if List.for_all Option.is_none mappings
  then None
  else Some (runtime_call "map_members" [ x; J.Tuple (List.map as_mapper mappings) ])
;;

let callback_result ~input ret args =
  let result = callback_value ~input ret x in
  let updates =
    List.mapi
      (fun i ty ->
         Option.map (fun child -> i, callback_value ~input child x) (Kinds.callback_inout ty))
      args
    |> List.filter_map Fun.id
  in
  match updates with
  | [] -> result
  | updates ->
    let fields =
      Option.to_list (Option.map (fun expr -> "result", as_mapper (Some expr)) result)
      @ List.filter_map
          (fun (i, mapping) ->
             Option.map (fun expr -> Printf.sprintf "arg%d" (i + 1), as_mapper (Some expr)) mapping)
          updates
    in
    if fields = []
    then None
    else
      Some
        (runtime_call
           "map_members"
           [ x; J.Tuple (List.map (fun (name, mapper) -> J.Assign (id name, mapper)) fields) ])
;;

let shim_value ty arg =
  match Kinds.kind ty with
  | Handle _ -> runtime_call "unwrap" [ arg ]
  | Accessor _ when Kinds.handle_collection ty <> None -> base_call "map" [ runtime "unwrap"; arg ]
  | Array _ | Accessor _ ->
    Option.value ~default:(runtime_call "as_array" [ arg ]) (transform_handles ~input:true ty arg)
  | _ -> Option.value ~default:arg (transform_handles ~input:true ty arg)
;;

let argument (p : param) =
  let arg = id p.name in
  match Kinds.kind p.ty.ty with
  | Callback (ret, args) ->
    let arguments = callback_arguments ~input:false args in
    let result = callback_result ~input:true ret args in
    (match arguments, result with
     | None, None -> arg
     | _ -> runtime_call "wrap_callback" [ arg; as_mapper arguments; as_mapper result ])
  | _ -> shim_value p.ty.ty arg
;;

let formals_of = Overload.formals
let formal_names f = List.map (fun (p : param) -> p.name) (formals_of f)
let formal_parameters f = List.map (fun (p : param) -> J.name p.name) (formals_of f)

let call_native f =
  let receiver = if Plan.has_receiver f then [ self_ptr ] else [] in
  native_call (c_function f) (receiver @ List.map argument (formals_of f))
;;

let res = id "res"
let result_field = J.Dot (res, "result")
let set_field name value = J.Assign (res, runtime_call "with_field" [ res; J.Sym name; value ])

let body f =
  let c = call_native f in
  let ret = Function.ret f in
  let wrap_collection cls value =
    base_call
      "map"
      [ lambda [ "x" ] [ runtime_call "wrap_handle" [ id (julia_class cls); x ] ]; value ]
  in
  let output_collections =
    List.filter_map
      (fun (p : param) ->
         if Plan.gives_output p
         then (
           let target = J.Dot (res, p.name) in
           let mapped =
             match Kinds.handle_collection p.ty.ty with
             | Some cls -> Some (wrap_collection cls target)
             | None -> transform_handles ~input:false p.ty.ty target
           in
           Option.map (fun expr -> set_field p.name expr) mapped)
         else None)
      (Function.params f)
  in
  let results mapping = [ J.Assign (res, c) ] @ mapping @ output_collections @ [ res ] in
  let replace_result expr = set_field "result" expr in
  match Kinds.kind ret.ty with
  | Accessor _ when Kinds.handle_collection ret.ty <> None ->
    let cls = Option.get (Kinds.handle_collection ret.ty) in
    let wrap = wrap_collection cls in
    if Plan.has_outputs f then results [ replace_result (wrap result_field) ] else [ wrap c ]
  | Callback (result, args) ->
    let wrap value =
      let named label = function
        | None -> []
        | Some expr -> [ J.named label (as_mapper (Some expr)) ]
      in
      J.Call
        ( runtime "make_callback"
        , [ J.arg value
          ; J.arg (J.Str (Julia_types.callback_invoke ret.ty))
          ; J.arg (J.Int (List.length args))
          ; J.arg (id "_lib")
          ]
          @ named "map_arguments" (callback_arguments ~input:true args)
          @ named "map_result" (callback_result ~input:false result args) )
    in
    if Plan.has_outputs f then results [ replace_result (wrap result_field) ] else [ wrap c ]
  | _ ->
    (match Plan.has_outputs f, handle_class ret.ty with
     | false, Some cls -> [ runtime_call "wrap_handle" [ id (julia_class cls); c ] ]
     | false, None ->
       if Plan.is_unit ret.ty
       then [ c ]
       else [ Option.value ~default:c (transform_handles ~input:false ret.ty c) ]
     | true, Some cls ->
       results
         [ replace_result (runtime_call "wrap_handle" [ id (julia_class cls); result_field ]) ]
     | true, None ->
       let output =
         transform_handles ~input:false ret.ty result_field
         |> Option.map replace_result
         |> Option.to_list
       in
       if output = [] && output_collections = [] then [ c ] else results output)
;;

let score ty =
  match Julia_types.score_routine ty with
  | Some routine -> native_call routine [ shim_value ty x ]
  | None ->
    (match Kinds.kind ty with
     | Callback _ -> J.Raw "(x === nothing || XportRuntime.is_callable(x)) ? 0.0 : Inf"
     | _ -> J.Lit "Inf")
;;

let dispatch ?(receiver = false) ~rank ~score_types ~label ~formals ~body candidates =
  let candidate f =
    let scores =
      List.map
        (fun (p : param) ->
           score_types := p.ty.ty :: !score_types;
           let test = score p.ty.ty in
           lambda
             [ "x" ]
             ((if p.ty.access.nullable
               then [ J.If (J.Binary ("===", x, nothing), [ J.Raw "return 0.0" ], []) ]
               else [])
              @ [ test ]))
        (formals_of f)
    in
    runtime_call
      "make_candidate"
      [ J.Vector (List.map (fun n -> J.Str n) (formal_names f))
      ; J.Vector scores
      ; J.Int (if receiver then rank f else 0)
      ]
  in
  let table = J.Vector (List.map candidate candidates) in
  let table_id = Digest.to_hex (Digest.string (J.print table)) in
  let invoke f = lambda (formal_parameters f) (body f) in
  runtime_call
    "dispatch_overload"
    ([ J.Str label
     ; J.Raw "Any[args...]"
     ; formals
     ; runtime_call "overload_table" [ J.Str table_id; lambda [] [ table ] ]
     ; lambda [ "i" ] [ J.Index (J.Tuple (List.map invoke candidates), id "i") ]
     ]
     @ if receiver then [ self_ptr ] else [])
;;

let variadic = [ "args..."; "; kwargs..." ]

(* A Julia signature describes the values that identify a C++ overload. Conversion of the
   selected arguments still happens in the shim. An unknown type can overlap any signature. *)
type signature =
  | Any
  | Named of string
  | Union of signature list
  | Array of signature
  | Tuple of signature list

let signed = [ "Int8"; "Int16"; "Int32"; "Int64" ]
let unsigned = [ "UInt8"; "UInt16"; "UInt32"; "UInt64" ]
let integers = List.map (fun n -> Named n) (signed @ unsigned)
let floats = [ Named "Float32"; Named "Float64" ]

let scalar_type = function
  | Bool -> Named "Bool"
  | I8 -> Named "Int8"
  | I16 -> Named "Int16"
  | I32 -> Named "Int32"
  | I64 -> Named "Int64"
  | U8 -> Named "UInt8"
  | U16 -> Named "UInt16"
  | U32 -> Named "UInt32"
  | U64 -> Named "UInt64"
  | F32 -> Named "Float32"
  | F64 -> Named "Float64"
;;

let union types =
  if List.mem Any types
  then Any
  else (
    match types with
    | [ ty ] -> ty
    | types -> Union types)
;;

let rec takes_integer = function
  | Union ts -> Union ts = Union integers || List.exists takes_integer ts
  | Named name -> List.mem (Named name) integers
  | Array t -> takes_integer t
  | Any | Tuple _ -> false
;;

(* The shim widens an integer to a float, so a float takes one where nothing else would. *)
let rec widen_floats = function
  | Union ts when ts = floats -> Union [ Union integers; Union floats ]
  | Union ts -> Union (List.map widen_floats ts)
  | Array t -> Array (widen_floats t)
  | t -> t
;;

let rec signature ~nominal_signature ~exact ty =
  match Kinds.kind ty with
  | Scalar d ->
    let ty = scalar_type d in
    if exact || ty = Named "Bool"
    then ty
    else if List.mem ty integers
    then Union integers
    else Union floats
  | String -> Named "String"
  | Enum _ -> Named "Symbol"
  | Handle _ | Struct _ -> nominal_signature ty
  | Tuple ts -> Tuple (List.map (signature ~nominal_signature ~exact) ts)
  | Optional t -> union [ Named "Nothing"; signature ~nominal_signature ~exact t ]
  | Array (t, _) | Accessor t -> Array (signature ~nominal_signature ~exact t)
  (* A tagged variant arrives as an index and a value, not as one of its alternatives. *)
  | Variant ts when Julia_profile.variant_problem ts = None ->
    let types = List.map (signature ~nominal_signature ~exact) ts in
    if List.exists takes_integer types then union types else union (List.map widen_floats types)
  | Variant _ | Callback _ | Pointer _ | Unit -> Any
;;

let rec signature_text = function
  | Any -> "Any"
  | Named name -> name
  | Union ts when ts = integers -> "Union{Signed,Unsigned}"
  | Union ts when ts = floats -> "AbstractFloat"
  | Union ts -> "Union{" ^ String.concat "," (List.map signature_text ts) ^ "}"
  | Array Any -> "AbstractArray"
  | Array t -> "AbstractArray{<:" ^ signature_text t ^ "}"
  | Tuple ts -> "Tuple{" ^ String.concat "," (List.map signature_text ts) ^ "}"
;;

let rec disjoint a b =
  match a, b with
  | Any, _ | _, Any -> false
  | Union ts, t | t, Union ts -> List.for_all (fun x -> disjoint x t) ts
  | Array a, Array b -> disjoint a b
  | Tuple a, Tuple b -> List.length a <> List.length b || List.exists2 disjoint a b
  | Named a, Named b -> a <> b
  | _ -> true
;;

let rec subtype a b =
  match a, b with
  | _, Any -> true
  | Union ts, t -> List.for_all (fun x -> subtype x t) ts
  | t, Union ts -> List.exists (subtype t) ts
  | Array a, Array b -> subtype a b
  | Tuple a, Tuple b -> List.length a = List.length b && List.for_all2 subtype a b
  | _ -> a = b
;;

let parameter_signature ~nominal_signature ~exact (p : param) =
  let ty = signature ~nominal_signature ~exact p.ty.ty in
  if p.ty.access.nullable then union [ Named "Nothing"; ty ] else ty
;;

let signatures ~nominal_signature ~exact f =
  List.map (parameter_signature ~nominal_signature ~exact) (formals_of f)
;;

let distinguish a b = List.exists2 disjoint a b
let resolvable a b = distinguish a b || List.for_all2 subtype a b <> List.for_all2 subtype b a

let typed_formals f types =
  List.map2 (fun name ty -> name ^ "::" ^ signature_text ty) (formal_parameters f) types
;;

(* Use broad Julia numeric families when they order the overloads and exact Julia types when the
   provider overloads on numeric width or array element type. *)
let native_signatures ~nominal_signature candidates =
  let narrow = List.map (fun f -> f, signatures ~nominal_signature ~exact:false f) candidates in
  let integer_at i = List.exists (fun (_, types) -> takes_integer (List.nth types i)) narrow in
  let broad =
    List.map
      (fun (f, types) -> f, List.mapi (fun i t -> if integer_at i then t else widen_floats t) types)
      narrow
  in
  List.map
    (fun (f, types) ->
       let others =
         List.filter_map
           (fun (g, ts) ->
              if Function.export_symbol f = Function.export_symbol g then None else Some ts)
           broad
       in
       if List.for_all (resolvable types) others
       then f, types
       else f, signatures ~nominal_signature ~exact:true f)
    broad
;;

let invoke name prefix args = J.Call (id name, List.map J.arg (prefix @ args))

(* The const overload that takes the same inputs as [f], reachable only through a read-only handle. *)
let const_twin candidates f = List.find_opt (Overload.const_overload f) candidates

(* Julia's own dispatch picks the method. Only overloads it cannot order by type need the scorer. *)
let overloads
      ~nominal_signature
      ~score_types
      ~name
      ~label
      ?(prefix = [])
      ?(receiver = false)
      ~body
      all
  =
  let twin f = if receiver then const_twin all f else None in
  let candidates =
    List.filter
      (fun g ->
         not
           (List.exists
              (fun f ->
                 Option.map Function.export_symbol (twin f) = Some (Function.export_symbol g))
              all))
      all
  in
  let rank f = if twin f = None then Overload.receiver_rank ~candidates:all f else 0 in
  let body f =
    match twin f with
    | None -> body f
    | Some g -> [ J.If (J.Dot (self_ptr, "read_only"), body g, body f) ]
  in
  let self = if prefix = [] then [] else [ id "self" ] in
  let formals_name = "#" ^ name ^ "#formals" in
  let by_name values =
    J.If
      ( J.Raw "!isempty(kwargs)"
      , [ return
            (runtime_call
               "by_name"
               [ id name; J.Str label; id formals_name; J.Tuple self; values; id "kwargs" ])
        ]
      , [] )
  in
  let method_ f formals =
    J.Function
      ( name
      , prefix @ formals @ [ "; kwargs..." ]
      , by_name (J.Tuple (List.map id (formal_names f))) :: body f )
  in
  let groups = Overload.groups (fun f -> string_of_int (List.length (formals_of f))) candidates in
  let methods, unresolved =
    List.split
      (List.map
         (fun group ->
            match group with
            | [ f ] -> [ method_ f (formal_parameters f) ], []
            | _ ->
              let signatures = native_signatures ~nominal_signature group in
              let separated_by test (f, types) =
                List.for_all
                  (fun (g, ts) ->
                     Function.export_symbol f = Function.export_symbol g || test types ts)
                  signatures
              in
              let native, ambiguous =
                if List.for_all (separated_by resolvable) signatures
                then signatures, []
                else List.partition (separated_by distinguish) signatures
              in
              ( List.map (fun (f, types) -> method_ f (typed_formals f types)) native
              , List.map fst ambiguous ))
         groups)
  in
  let otherwise =
    match List.concat unresolved with
    | [] -> runtime_call "no_match" [ J.Str label; id formals_name; id "args" ]
    | fs -> dispatch ~rank ~score_types ~receiver ~label ~formals:(id formals_name) ~body fs
  in
  let formals =
    List.map (fun f -> J.Vector (List.map (fun n -> J.Str n) (formal_names f))) candidates
  in
  J.Assign (id formals_name, J.Vector formals)
  :: J.Function (name, prefix @ variadic, [ by_name (id "args"); otherwise ])
  :: List.concat methods
;;

let overloaded_function ~nominal_signature ~score_types = function
  | [ f ] -> [ J.Function (julia_function f, formal_parameters f, body f) ]
  | f :: _ as fs ->
    overloads
      ~nominal_signature
      ~score_types
      ~name:(julia_function f)
      ~label:(julia_function f)
      ~body
      fs
  | [] -> assert false
;;

(* A member is its key and the top-level function [getproperty] binds to the object. *)
let receiver_parameter cname = "self::" ^ J.name cname

let overloaded_method ~nominal_signature ~score_types cname = function
  | [ f ] ->
    let name = "#" ^ c_function f in
    let formals = receiver_parameter cname :: formal_parameters f in
    (Function.name f, name), [ J.Function (name, formals, body f) ]
  | f :: _ as fs ->
    let label = Function.name f in
    let name = "#" ^ c_function f in
    let receiver =
      List.exists Overload.receiver_writable fs
      && List.exists (fun f -> not (Overload.receiver_writable f)) fs
    in
    let definitions =
      overloads
        ~nominal_signature
        ~score_types
        ~name
        ~label
        ~prefix:[ receiver_parameter cname ]
        ~receiver
        ~body
        fs
    in
    (label, name), definitions
  | [] -> assert false
;;

let construct cname value = J.Call (id cname, [ J.arg value ])

let constructors ~nominal_signature ~score_types c ctors =
  let cname = julia_class c in
  let normal, overrides = List.partition (fun f -> Function.name f = "new") ctors in
  match overrides with
  | [] ->
    (match normal with
     | [ ctor ] ->
       [ J.Function (cname, formal_parameters ctor, [ construct cname (call_native ctor) ]) ]
     | [] ->
       [ J.Function
           ( cname
           , variadic
           , [ runtime_call
                 "invalid_argument"
                 [ J.Str
                     (Printf.sprintf
                        "%s cannot be created from Julia: it has no usable constructor"
                        cname)
                 ]
             ] )
       ]
     | ctors ->
       overloads
         ~nominal_signature
         ~score_types
         ~name:cname
         ~label:cname
         ~body:(fun f -> [ construct cname (call_native f) ])
         ctors)
  | first :: _ ->
    let prefix = ".override." in
    let names =
      List.filter_map
        (fun n ->
           if String.starts_with ~prefix n
           then Some (String.sub n (String.length prefix) (String.length n - String.length prefix))
           else None)
        (formal_names first)
    in
    let setup =
      J.Assign
        ( id "callbacks"
        , runtime_call
            "override_table"
            [ id "overrides"; J.Vector (List.map (fun n -> J.Str n) names) ] )
    in
    let override_name = "#" ^ c_function first ^ "_override" in
    let override_definitions =
      overloads
        ~nominal_signature
        ~score_types
        ~name:override_name
        ~label:cname
        ~body:(fun f -> [ call_native f ])
        overrides
    in
    let overridden =
      construct cname (invoke override_name [] [ J.Raw "args...; kwargs..., callbacks..." ])
    in
    let regular_name = "#" ^ c_function first ^ "_regular" in
    let regular_definitions =
      match normal with
      | [] -> []
      | [ f ] -> [ J.Function (regular_name, formal_parameters f, [ call_native f ]) ]
      | ctors ->
        overloads
          ~nominal_signature
          ~score_types
          ~name:regular_name
          ~label:cname
          ~body:(fun f -> [ call_native f ])
          ctors
    in
    let otherwise =
      if normal = []
      then [ setup; overridden ]
      else
        [ J.If
            ( J.Binary ("===", id "overrides", nothing)
            , [ construct cname (invoke regular_name [] [ J.Raw "args...; kwargs..." ]) ]
            , [ setup; overridden ] )
        ]
    in
    regular_definitions
    @ override_definitions
    @ [ J.Function (cname, [ "args..."; "; overrides = nothing"; "kwargs..." ], otherwise) ]
;;

let release_member c =
  let symbol = c_function (Class.release c) in
  let name = "#" ^ symbol in
  ( ("release", name)
  , J.Function
      (name, [ receiver_parameter (julia_class c) ], [ native_call symbol [ self_ptr ]; nothing ]) )
;;

let with_return exprs =
  match List.rev exprs with
  | last :: rest -> List.rev (return last :: rest)
  | [] -> []
;;

let branch key yes rest = J.If (J.Binary ("===", id "name", J.Sym key), yes, rest)

let class_type c =
  let cname = julia_class c in
  J.Struct
    { is_mutable = true
    ; name = cname
    ; super = Some "XportRuntime.Object"
    ; fields = [ "ptr", Some "XportRuntime.Handle" ]
    ; members =
        [ J.Raw (Printf.sprintf "%s(handle::XportRuntime.Handle) = new(handle)" (J.name cname)) ]
    }
;;

let class_ ~nominal_signature ~score_types c ~ctors ~methods ~accessors =
  let cname = julia_class c in
  let is_kind pick f = pick (Function.kind f) in
  let getters =
    List.filter
      (is_kind (function
         | Getter _ -> true
         | _ -> false))
      accessors
  in
  let setter_of g =
    List.find_opt
      (fun f ->
         is_kind
           (function
             | Setter _ -> true
             | _ -> false)
           f
         && Function.name f = Function.name g)
      accessors
  in
  let methods, definitions =
    List.split
      (List.map
         (overloaded_method ~nominal_signature ~score_types cname)
         (Overload.groups Function.name methods))
  in
  let release, release_definition = release_member c in
  let bound (key, name) = key, [ return (runtime_call "BoundMethod" [ id name; id "self" ]) ] in
  let reads =
    (("ptr", [ return self_ptr ]) :: List.map bound (release :: methods))
    @ List.map (fun g -> Function.name g, with_return (body g)) getters
  in
  let unknown = runtime_call "no_member" [ J.Str cname; id "name" ] in
  let chain entries fallback =
    List.fold_right (fun (key, yes) rest -> [ branch key yes rest ]) entries fallback
  in
  let writes =
    List.map
      (fun g ->
         let key = Function.name g in
         ( key
         , match setter_of g with
           | Some s ->
             (match formals_of s with
              | (p : param) :: _ when p.name <> "value" -> [ J.Assign (id p.name, id "value") ]
              | _ -> [])
             @ body s
             @ [ return (id "value") ]
           | None -> [ runtime_call "invalid_argument" [ J.Str (key ^ " is read-only") ] ] ))
      getters
  in
  let receiver = J.arg (J.Raw ("self::" ^ J.name cname)) in
  let keys = List.map (fun (key, _) -> J.Sym key) reads in
  let properties = [ "self::" ^ J.name cname; "name::Symbol" ] in
  constructors ~nominal_signature ~score_types c ctors
  @ (release_definition :: List.concat definitions)
  @ [ J.Function ("Base.getproperty", properties, chain reads [ unknown ])
    ; J.Function ("Base.setproperty!", properties @ [ "value" ], chain writes [ unknown ])
    ; J.Assign (J.Call (J.Raw "Base.propertynames", [ receiver ]), J.Tuple keys)
    ]
;;

let operators methods =
  List.map (fun (o : Operators.t) -> o.op, o.unary, o.member) (Operators.of_methods methods)
;;

let ops (v : Select.view) =
  let cname = julia_class v.owner in
  List.map
    (fun (op, unary, member) ->
       let right = if unary then [] else [ J.arg (id "e2") ] in
       J.Assign
         ( J.Call (J.Raw ("Base.:(" ^ op ^ ")"), J.arg (J.Raw ("e1::" ^ J.name cname)) :: right)
         , J.Call (J.Dot (id "e1", member), right) ))
    (operators v.view_methods)
;;

let struct_ (s, _) =
  J.Struct
    { is_mutable = false
    ; name = julia_struct s
    ; super = None
    ; fields = List.map (fun (f : field) -> f.name, None) (Struct.fields s)
    ; members = []
    }
;;

let generate ~runtime_path ~library ~functions ~classes ~structs ~exports =
  let score_types = ref [] in
  let handle_signature c =
    let derived =
      List.filter_map
        (fun (v : Select.view) ->
           if
             List.exists (fun (base, _) -> Class.equal base c) (Select.base_distances v.owner)
             && not (Class.equal v.owner c)
           then Some (Named (J.name (julia_class v.owner)))
           else None)
        classes
    in
    union (Named (J.name (julia_class c)) :: derived)
  in
  let nominal_signature ty =
    match Kinds.kind ty with
    | Handle c -> handle_signature c
    | Struct s ->
      if List.exists (fun (record, _) -> Struct.equal record s) structs
      then Named (J.name (julia_struct s))
      else (
        let names = List.map (fun (f : field) -> J.Sym f.name) (Struct.fields s) in
        Named ("NamedTuple{" ^ J.print (J.Tuple names) ^ "}"))
    | _ -> assert false
  in
  let definitions =
    List.map (fun (v : Select.view) -> class_type v.owner) classes
    @ List.map struct_ structs
    @ List.concat_map
        (overloaded_function ~nominal_signature ~score_types)
        (Overload.groups julia_function functions)
    @ List.concat_map
        (fun (v : Select.view) ->
           class_
             ~nominal_signature
             ~score_types
             v.owner
             ~ctors:v.view_ctors
             ~methods:v.view_methods
             ~accessors:v.view_accessors
           @ ops v)
        classes
  in
  let shim_library = "lib" ^ c_identifier library ^ "_shim" in
  let preamble =
    [ J.Raw "import Libdl"
    ; J.Raw ("include(" ^ J.string runtime_path ^ ")")
    ; J.Raw "const XportError = XportRuntime.XportError"
    ; J.Raw
        (Printf.sprintf
           "const _lib = joinpath(@__DIR__, \"..\", \"deps\", %s * \".\" * Libdl.dlext)"
           (J.string shim_library))
    ; J.Function
        ( "__init__"
        , []
        , [ J.Call
              ( id "ccall"
              , [ J.arg (J.Tuple [ J.Sym "xp_jl_init"; id "_lib" ])
                ; J.arg (id "Cvoid")
                ; J.arg (J.Tuple [ id "Any"; id "Any" ])
                ; J.arg (id "XportRuntime")
                ; J.arg (J.Raw "@__MODULE__")
                ] )
          ] )
    ]
  in
  let export = J.Raw ("export " ^ String.concat ", " (List.map J.name ("XportError" :: exports))) in
  ( "# Generated by xport, do not edit.\n\n"
    ^ J.print (J.Module (c_identifier library, preamble @ definitions @ [ export ]))
    ^ "\n"
  , List.rev !score_types )
;;
