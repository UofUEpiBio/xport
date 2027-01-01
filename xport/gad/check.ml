open Gad_schema

let qualified f = String.concat "::" (Function.scope f @ [ Function.name f ])

let is_handle t =
  match Type.kind t with
  | Handle _ -> true
  | _ -> false
;;

let is_collection t =
  match Type.kind t with
  | Array _ | Accessor _ -> true
  | _ -> false
;;

let class_of_kind = function
  | Free -> None
  | Ctor c | Dtor c | Method c | Getter c | Setter c | ToValue c | ToValueMethod c | FromValue c ->
    Some c
;;

let kind_name = function
  | Free -> "free"
  | Ctor _ -> "constructor"
  | Dtor _ -> "release"
  | Method _ -> "method"
  | Getter _ -> "getter"
  | Setter _ -> "setter"
  | ToValue _ | ToValueMethod _ -> "value extractor"
  | FromValue _ -> "value factory"
;;

let check_use ~problem ~nparams what (u : type_use) =
  match u.access.own with
  | (Shared | Weak) when not (is_handle u.ty || is_collection u.ty) ->
    problem (Printf.sprintf "%s is shared or weak but is neither a handle nor a collection" what)
  | Borrowed (Param n) when n < 0 || n >= nparams ->
    problem (Printf.sprintf "%s is borrowed from parameter %d, which does not exist" what n)
  | _ -> ()
;;

let check_use_metadata ~problem ~allow_view label (use : type_use) =
  let kind = Type.kind use.ty in
  (match use.invocation, kind with
   | Some _, Callback _ | None, _ -> ()
   | Some _, _ -> problem (label ^ " states an invocation context but is not a callable"));
  List.iter
    (fun (constraint_ : constraint_fact) ->
       if not (Constraint.compatible kind constraint_.test)
       then problem (label ^ " has an incompatible constraint"))
    use.constraints;
  match use.layout with
  | None -> ()
  | Some Copy when is_collection use.ty -> ()
  | Some Copy -> problem (label ^ " is not a collection")
  | Some View ->
    (match kind with
     | Array (element, _)
       when allow_view && (Type.kind element = Scalar F64 || Type.kind element = Scalar I32) -> ()
     | _ -> problem "a view requires a single array result of double or int")
;;

let is_integer_scalar t =
  match Type.kind t with
  | Scalar (I8 | I16 | I32 | I64 | U8 | U16 | U32 | U64) -> true
  | _ -> false
;;

let children t =
  match Type.kind t with
  | Optional c | Pointer (c, _) | Array (c, _) | Accessor c -> [ c ]
  | Variant cs | Tuple cs -> cs
  | Callback (r, ps) -> r :: ps
  | Unit | Scalar _ | String | Enum _ | Struct _ | Handle _ -> []
;;

let check_type ~problem t =
  let name = Type.display t in
  (match Type.kind t with
   | Pointer (pointee, i) ->
     (match Type.kind pointee with
      | Unit | Handle _ | Callback _ | Pointer _ ->
        problem
          (Printf.sprintf
             "%s: a pointer must refer to a value, not a handle, callable or another pointer"
             name)
      | _ -> ());
     (match i.extent with
      | Count n when n < 1 -> problem (Printf.sprintf "%s: an element count must be positive" name)
      | _ -> ())
   | _ -> ());
  List.iter
    (fun c ->
       match Type.kind c with
       | Pointer (_, { extent = FromParam _; _ }) ->
         problem
           (Printf.sprintf
              "%s: an extent taken from a parameter is only valid on a parameter itself"
              name)
       | _ -> ())
    (children t)
;;

let check_extent ~problem ~params what (u : type_use) ~self =
  match Type.kind u.ty with
  | Pointer (_, { extent = FromParam n; _ }) ->
    if n < 0 || n >= List.length params || n = self
    then
      problem
        (Printf.sprintf
           "%s takes its extent from parameter %d, which does not exist or is itself"
           what
           n)
    else (
      match List.nth params n with
      | (q : param) when is_integer_scalar q.ty.ty && q.dir = In -> ()
      | q ->
        problem
          (Printf.sprintf "%s takes its extent from %s, which is not an integer input" what q.name))
  | _ -> ()
;;

let check_function ~problem f =
  let name = qualified f in
  let problem fmt = Printf.ksprintf (fun s -> problem (name ^ ": " ^ s)) fmt in
  let params = Function.params f in
  let nparams = List.length params in
  (match Function.kind f with
   | Free | Ctor _ | ToValue _ | FromValue _ -> ()
   | (Dtor c | Method c | Getter c | Setter c | ToValueMethod c) as kind ->
     (match params with
      | [] -> problem "a %s has no receiver parameter" (kind_name kind)
      | self :: _ ->
        if self.name <> "self"
        then problem "the first parameter of a %s is called %s, not self" (kind_name kind) self.name;
        (match Type.kind self.ty.ty with
         | Handle c' when Class.equal c c' -> ()
         | _ -> problem "the receiver is not a handle of its own class")));
  (match Function.kind f with
   | Ctor c ->
     (match Type.kind (Function.ret f).ty with
      | Handle c' when Class.equal c c' && (Function.ret f).access.own = Owned -> ()
      | _ -> problem "a constructor must return an owned handle of its class")
   | _ -> ());
  List.iteri
    (fun i (p : param) ->
       check_use ~problem:(fun s -> problem "%s" s) ~nparams ("parameter " ^ p.name) p.ty;
       check_use_metadata ~problem:(problem "%s") ~allow_view:false ("parameter " ^ p.name) p.ty;
       check_extent ~problem:(fun s -> problem "%s" s) ~params ("parameter " ^ p.name) p.ty ~self:i;
       if p.dir <> In && is_handle p.ty.ty
       then problem "parameter %s is a handle but is an output (only values come back)" p.name)
    params;
  check_use ~problem:(fun s -> problem "%s" s) ~nparams "the result" (Function.ret f);
  check_use_metadata
    ~problem:(problem "%s")
    ~allow_view:(List.for_all (fun (p : param) -> p.dir = In) params)
    "the result"
    (Function.ret f);
  (match Type.kind (Function.ret f).ty with
   | Pointer (_, { extent = FromParam _; _ }) ->
     problem "a result cannot take its extent from a parameter"
   | _ -> ());
  let names = List.map (fun (p : param) -> p.name) params in
  if List.length (List.sort_uniq compare names) <> List.length names
  then problem "two parameters have the same name"
;;

let check_class ~problem c =
  let name = String.concat "::" (Class.scope c @ [ Class.name c ]) in
  let problem fmt = Printf.ksprintf (fun s -> problem (name ^ ": " ^ s)) fmt in
  let owned_by kind_matches what fs =
    List.iter
      (fun f ->
         if
           not
             (match class_of_kind (Function.kind f) with
              | Some c' -> Class.equal c c' && kind_matches (Function.kind f)
              | None -> false)
         then problem "%s is listed as a %s of the class but is not" (qualified f) what)
      fs
  in
  owned_by
    (function
      | Ctor _ -> true
      | _ -> false)
    "constructor"
    (Class.ctors c);
  owned_by
    (function
      | Method _ | ToValueMethod _ -> true
      | _ -> false)
    "method"
    (Class.methods c);
  owned_by
    (function
      | Getter _ | Setter _ -> true
      | _ -> false)
    "field accessor"
    (Class.accessors c);
  owned_by
    (function
      | Dtor _ -> true
      | _ -> false)
    "release"
    [ Class.release c ]
;;

let check_conversions ~problem functions classes =
  let is_class c (u : type_use) =
    match Type.kind u.ty with
    | Handle owner -> Class.equal c owner
    | _ -> false
  in
  List.iter
    (fun f ->
       match Function.kind f with
       | ToValueMethod _ -> problem (qualified f ^ ": a member value extractor belongs in its class")
       | (ToValue c | FromValue c) when not (List.exists (Class.equal c) classes) ->
         problem (qualified f ^ ": the class of the value conversion is missing from the API")
       | _ -> ())
    functions;
  let check c =
    let of_class kind f =
      match kind (Function.kind f) with
      | Some owner -> Class.equal c owner
      | None -> false
    in
    let extracts =
      List.filter
        (of_class (function
           | ToValue c | ToValueMethod c -> Some c
           | _ -> None))
        (Class.methods c @ functions)
    in
    let factories =
      List.filter
        (of_class (function
           | FromValue c -> Some c
           | _ -> None))
        functions
    in
    match extracts, factories with
    | [], [] -> ()
    | [ extract ], ([] | [ _ ]) ->
      let output = Function.ret extract in
      (match Function.params extract, Type.kind output.ty with
       | [ p ], Struct record
         when p.dir = In
              && is_class c p.ty
              && (not p.ty.access.writable)
              && (not p.ty.access.nullable)
              && output.access.own = Owned ->
         List.iter
           (fun factory ->
              let ret = Function.ret factory in
              match Function.params factory with
              | [ p ]
                when p.dir = In
                     && is_class c ret
                     && ret.access.own = Owned
                     &&
                     match Type.kind p.ty.ty with
                     | Struct s -> Struct.equal s record
                     | _ -> false -> ()
              | _ -> problem (qualified factory ^ ": invalid value factory signature"))
           factories
       | _ -> problem (qualified extract ^ ": invalid value extractor signature"))
    | _ ->
      problem
        (String.concat "::" (Class.scope c @ [ Class.name c ])
         ^ ": value conversion requires one extractor and at most one factory")
  in
  List.iter check classes
;;

let validate g =
  let problems = ref [] in
  let problem s = problems := s :: !problems in
  let api = Graph.root g in
  List.iter (check_type ~problem) (Api.types api);
  check_conversions ~problem (Api.functions api) (Api.classes api);
  List.iter (check_function ~problem) (Api.functions api);
  List.iter
    (fun c ->
       check_class ~problem c;
       List.iter
         (check_function ~problem)
         ((Class.release c :: Class.ctors c) @ Class.methods c @ Class.accessors c))
    (Api.classes api);
  match List.rev !problems with
  | [] -> Ok ()
  | ps -> Error ps
;;
