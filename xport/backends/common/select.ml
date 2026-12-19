open Gad

type klass =
  { cls : Class.t
  ; ctors : Function.t list
  ; methods : Function.t list
  ; accessors : Function.t list
  }

type view =
  { owner : Class.t
  ; view_ctors : Function.t list
  ; view_methods : Function.t list
  ; view_accessors : Function.t list
  }

type t =
  { functions : Function.t list
  ; classes : klass list
  ; views : view list
  ; emitted : Function.t list
  ; claims : Naming.Claims.t
  ; warnings : string list
  }

let is_getter f =
  match Function.kind f with
  | Getter _ -> true
  | _ -> false
;;

let is_setter f =
  match Function.kind f with
  | Setter _ -> true
  | _ -> false
;;

let run profile (naming : Naming.t) (g : Graph.t) =
  let api = Graph.root g in
  let warnings = ref [] in
  let skip f reason =
    warnings := Printf.sprintf "skipped %s: %s" (Naming.function_label f) reason :: !warnings
  in
  let keep f =
    match Profile.function_problem profile f with
    | Some reason ->
      skip f reason;
      false
    | None -> true
  in
  let claims = Naming.Claims.create () in
  let flat_function f = naming.flatten (Function.scope f) (Function.name f) in
  let flat_class c = naming.flatten (Class.scope c) (Class.name c) in
  let functions =
    Api.functions api
    |> List.filter keep
    |> Overload.groups Naming.function_label
    |> List.concat_map (function
      | [] -> []
      | f :: _ as group ->
        if Naming.Claims.claim claims (flat_function f)
        then group
        else (
          List.iter
            (fun f ->
               skip
                 f
                 (Printf.sprintf
                    "another declaration is already called %s in %s"
                    (flat_function f)
                    profile.Profile.name))
            group;
          []))
  in
  let classes =
    List.filter_map
      (fun c ->
         if not (Naming.Claims.claim claims (flat_class c))
         then (
           warnings
           := Printf.sprintf
                "skipped class %s: another declaration is already called %s in %s"
                (Naming.qualified (Class.scope c) (Class.name c))
                (flat_class c)
                profile.Profile.name
              :: !warnings;
           None)
         else (
           let taken_names = ref [] in
           let member f =
             keep f
             &&
             match Naming.member_problem naming ~taken:!taken_names f with
             | Some reason ->
               skip f reason;
               false
             | None ->
               taken_names := Function.name f :: !taken_names;
               true
           in
           let ctors = List.filter keep (Class.ctors c) in
           let methods =
             Class.methods c
             |> List.filter keep
             |> Overload.groups Function.name
             |> List.concat_map (function
               | f :: _ as group when member f -> group
               | _ -> [])
           in
           let getters = List.filter is_getter (Class.accessors c) in
           let accessors =
             List.concat_map
               (fun getter ->
                  if member getter
                  then
                    getter
                    :: List.filter
                         (fun f -> is_setter f && Function.name f = Function.name getter && keep f)
                         (Class.accessors c)
                  else [])
               getters
           in
           Some { cls = c; ctors; methods; accessors }))
      (Api.classes api)
  in
  let emitted = functions @ List.concat_map (fun k -> k.ctors @ k.methods @ k.accessors) classes in
  let classes_by_id = Hashtbl.create (List.length classes) in
  let inherited_cache = Hashtbl.create (List.length classes) in
  List.iter (fun k -> Hashtbl.add classes_by_id (Class.node_id k.cls) k) classes;
  let rec inherited k =
    let key = Class.node_id k.cls in
    match Hashtbl.find_opt inherited_cache key with
    | Some members -> members
    | None ->
      let members = visible_members k in
      Hashtbl.add inherited_cache key members;
      members
  and visible_members k =
    let own = k.methods @ k.accessors in
    let bases =
      Class.bases k.cls
      |> List.filter_map (fun c -> Hashtbl.find_opt classes_by_id (Class.node_id c))
      |> List.map inherited
    in
    let names members = List.map Function.name members |> List.sort_uniq String.compare in
    let legal f =
      match Function.params f with
      | { ty = { ty; _ }; _ } :: _ ->
        (match Kinds.kind ty with
         | Handle owner -> List.exists (Class.equal owner) (Class.upcasts k.cls)
         | _ -> false)
      | _ -> false
    in
    let inherited name =
      let group members = List.filter (fun f -> Function.name f = name) members in
      let groups =
        List.filter_map
          (fun members ->
             match group members with
             | [] -> None
             | fs -> Some fs)
          bases
      in
      let symbols fs = List.sort String.compare (List.map Function.export_symbol fs) in
      match groups with
      | first :: rest when List.for_all (fun fs -> symbols fs = symbols first) rest ->
        List.filter legal first
      | _ -> []
    in
    let own_names = names own in
    own
    @ List.concat_map
        inherited
        (List.filter (fun name -> not (List.mem name own_names)) (names (List.concat bases)))
  in
  let views =
    List.map
      (fun k ->
         let methods, accessors =
           List.partition (fun f -> not (is_getter f || is_setter f)) (inherited k)
         in
         { owner = k.cls; view_ctors = k.ctors; view_methods = methods; view_accessors = accessors })
      classes
  in
  { functions; classes; views; emitted; claims; warnings = List.rev !warnings }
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
       target, Option.value distance ~default:(Hashtbl.length distances + 1))
    (Class.upcasts c)
;;
