open Gad
module Kinds = Xport_backend_common.Kinds
module Call_plan = Xport_backend_common.Call_plan
module Overload = Xport_backend_common.Overload

type value =
  | Bool of bool
  | Int of dtype * int64
  | Float of float
  | Text of string
  | Handle of int
  | Function of int
  | View of int
  | Inout of int * value
  | Absent of Type.t
  | Struct of (string * value) list
  | Tuple of value list
  | Variant of int * value
  | List of Type.t * value list
  | Tensor of dtype * int list * value list

type failure =
  { kind : int
  ; type_name : string
  ; message : string
  }

type outcome =
  | Returned of value list
  | Failed of failure

type event =
  | Call of call
  | Invoke of invoke
  | Retain of
      { handle : int
      ; retained : int
      }
  | Release of int

and call =
  { seq : int
  ; func : Function.t
  ; receiver : int option
  ; args : value list
  ; events : event list
  ; outcome : outcome
  }

and invoke =
  { seq : int
  ; callee : int
  ; ret : Type.t
  ; params : Type.t list
  ; args : value list
  ; events : event list
  ; outcome : outcome
  }

type collection =
  { element : Type.t
  ; size : int option
  ; items : (int * value) list
  ; written : value option
  ; refused : bool (* the library rejected what was written *)
  }

type t =
  { library : string
  ; events : event list
  ; from_library : int -> bool
  ; invocations : (int * invoke list) list
  ; collection : int -> collection
  }

exception Invalid of string

let invalid fmt = Printf.ksprintf (fun message -> raise (Invalid message)) fmt

type function_value =
  { signature_ret : Type.t
  ; signature_params : Type.t list
  ; library_side : bool
  }

type view =
  { mutable content : collection
  ; writer : bool option (* for an inout argument, whether the library is the one writing *)
  }

(* A call, callback or access whose results are still to come. *)
type frame =
  { opened : int
  ; mutable inside : event list (* newest first *)
  ; results : unit -> value list
  ; close : event list -> outcome -> event list
  }

type reader =
  { mutable records : Tracefile.record list
  ; mutable position : int (* of the last record taken, for messages *)
  ; symbols : (string, Function.t) Hashtbl.t
  ; functions : (int, function_value) Hashtbl.t
  ; views : (int, view) Hashtbl.t
  ; stacks : (int, frame list) Hashtbl.t (* the open frames of each thread *)
  ; mutable thread : int (* of the last record that names one *)
  ; mutable top : event list (* newest first *)
  }

let next r =
  match r.records with
  | record :: rest ->
    r.records <- rest;
    r.position <- r.position + 1;
    record
  | [] -> invalid "the trace ends in the middle of a call"
;;

let count r =
  match next r with
  | Count n -> n
  | _ -> invalid "expected a count"
;;

let handle r =
  match next r with
  | Handle { object_id; _ } -> object_id
  | _ -> invalid "expected a handle"
;;

let view_id r =
  match next r with
  | View { source } -> source
  | _ -> invalid "expected a view"
;;

let add_view r id ?writer element =
  Hashtbl.replace
    r.views
    id
    { content = { element; size = None; items = []; written = None; refused = false }; writer }
;;

let element_of data dtype index =
  let signed n = Int (dtype, Int64.of_int n) in
  match (dtype : dtype) with
  | Bool -> Bool (String.get_uint8 data index <> 0)
  | I8 -> signed (String.get_int8 data index)
  | U8 -> signed (String.get_uint8 data index)
  | I16 -> signed (String.get_int16_le data (2 * index))
  | U16 -> signed (String.get_uint16_le data (2 * index))
  | I32 -> Int (dtype, Int64.of_int32 (String.get_int32_le data (4 * index)))
  | U32 ->
    Int (dtype, Int64.logand (Int64.of_int32 (String.get_int32_le data (4 * index))) 0xFFFF_FFFFL)
  | I64 | U64 -> Int (dtype, String.get_int64_le data (8 * index))
  | F32 -> Float (Int32.float_of_bits (String.get_int32_le data (4 * index)))
  | F64 -> Float (Int64.float_of_bits (String.get_int64_le data (8 * index)))
;;

let width : dtype -> int = function
  | Bool | I8 | U8 -> 1
  | I16 | U16 -> 2
  | I32 | U32 | F32 -> 4
  | I64 | U64 | F64 -> 8
;;

let tensor r dtype =
  match next r with
  | Array { shape; data; _ } ->
    let n = String.length data / width dtype in
    (* An empty array is recorded without a shape. *)
    let shape = if Array.length shape = 0 then [ 0 ] else Array.to_list shape in
    Tensor (dtype, shape, List.init n (element_of data dtype))
  | _ -> invalid "expected an array"
;;

(* [library_side] says whether the library made the value, which decides who implements a function. *)
let rec value r ~library_side ty =
  match Kinds.callback_inout ty with
  | Some pointee ->
    let id = view_id r in
    add_view r id ~writer:(not library_side) pointee;
    Inout (id, value r ~library_side pointee)
  | None ->
    let nested = value r ~library_side in
    (match Kinds.kind ty with
     | Unit -> invalid "a value of the unit type"
     | Scalar dtype ->
       (match next r with
        | Bool b -> Bool b
        | Int n | Uint n -> Int (dtype, n)
        | Float f -> Float f
        | _ -> invalid "expected a scalar")
     | String ->
       (match next r with
        | Blob s -> Text s
        | _ -> invalid "expected a string")
     | Enum e ->
       (match next r with
        | Int n ->
          (match
             List.find_opt
               (fun (en : enumerator) -> Int64.equal (Int64.of_int en.value) n)
               (Enum.enumerators e)
           with
           | Some en -> Text en.name
           | None -> invalid "%Ld is not a value of enum %s" n (Enum.name e))
        | _ -> invalid "expected an enum")
     | Struct s -> Struct (List.map (fun (f : field) -> f.name, nested f.ty) (Struct.fields s))
     | Handle _ ->
       let id = handle r in
       if Type.c_name ty = "xp_callback_borrowed" then ignore (count r);
       Handle id
     | Optional inner -> if count r = 0 then Absent inner else nested inner
     | Pointer _ -> invalid "a pointer of a form tracegen does not read"
     | Array (element, _) ->
       (match Kinds.kind element with
        | Scalar dtype -> tensor r dtype
        | _ ->
          let n = count r in
          List (element, List.init n (fun _ -> nested element)))
     | Accessor element ->
       let id = view_id r in
       add_view r id element;
       View id
     | Variant types ->
       (match next r with
        | Variant index -> Variant (index, nested (List.nth types index))
        | _ -> invalid "expected a variant")
     | Tuple types -> Tuple (List.map nested types)
     | Callback (ret, params) ->
       (match next r with
        | Function { callee } ->
          let id = callee in
          Hashtbl.replace
            r.functions
            id
            { signature_ret = ret; signature_params = params; library_side };
          Function id
        | _ -> invalid "expected a function"))
;;

let values r ~library_side types = List.map (value r ~library_side) types
let open_frames r thread = Option.value ~default:[] (Hashtbl.find_opt r.stacks thread)

(* Events belong to whatever their thread is in the middle of, if anything. *)
let emit r thread events =
  match open_frames r thread with
  | frame :: _ -> frame.inside <- List.rev_append events frame.inside
  | [] -> r.top <- List.rev_append events r.top
;;

let push r thread ~seq ?(results = fun () -> []) close =
  let frame = { opened = seq; inside = []; results; close } in
  Hashtbl.replace r.stacks thread (frame :: open_frames r thread)
;;

(* The thread whose innermost frame has this sequence number. *)
let thread_of r seq =
  Hashtbl.fold
    (fun thread frames found ->
       match frames with
       | frame :: _ when frame.opened = seq -> Some thread
       | _ -> found)
    r.stacks
    None
;;

let finish r thread outcome =
  match open_frames r thread with
  | frame :: outer ->
    Hashtbl.replace r.stacks thread outer;
    r.thread <- thread;
    let outcome = outcome frame in
    emit r thread (frame.close (List.rev frame.inside) outcome)
  | [] -> assert false
;;

let rec call r thread seq symbol =
  if symbol = "retain"
  then (
    let handle_ = handle r in
    let retained = ref 0 in
    let results () =
      retained := handle r;
      []
    in
    push r thread ~seq ~results (fun events -> function
      | Returned _ -> events @ [ Retain { handle = handle_; retained = !retained } ]
      | Failed _ -> events))
  else (
    let func =
      match Hashtbl.find_opt r.symbols symbol with
      | Some f -> f
      | None -> invalid "the GAD has no export symbol %s" symbol
    in
    let receiver = if Call_plan.has_receiver func then Some (handle r) else None in
    let inputs = List.map (fun (p : param) -> p.ty.ty) (Overload.formals func) in
    let args = values r ~library_side:false inputs in
    let results () =
      let ret = (Function.ret func).ty in
      let outputs =
        List.filter_map
          (fun (p : param) -> if Call_plan.gives_output p then Some p.ty.ty else None)
          (Function.params func)
      in
      let types = if Call_plan.is_unit ret then outputs else ret :: outputs in
      values r ~library_side:true types
    in
    push r thread ~seq ~results (fun events outcome ->
      [ Call { seq; func; receiver; args; events; outcome } ]))

and callback r thread seq callee =
  match Hashtbl.find_opt r.views callee with
  | Some view ->
    (* One element of an iteration. *)
    let library_side = Option.is_none view.writer in
    let item = value r ~library_side view.content.element in
    let items = view.content.items in
    view.content <- { view.content with items = items @ [ List.length items, item ] };
    push r thread ~seq (fun events _ -> events)
  | None ->
    let f =
      match Hashtbl.find_opt r.functions callee with
      | Some f -> f
      | None -> invalid "function %d is called before it is passed" callee
    in
    let args = values r ~library_side:(not f.library_side) f.signature_params in
    let results () =
      if Call_plan.is_unit f.signature_ret
      then []
      else [ value r ~library_side:f.library_side f.signature_ret ]
    in
    push r thread ~seq ~results (fun events outcome ->
      [ Invoke
          { seq; callee; ret = f.signature_ret; params = f.signature_params; args; events; outcome }
      ])

(* Accesses only fill in what a view holds; anything that happened during one is kept. *)
and access r thread seq source operation =
  let view =
    match Hashtbl.find_opt r.views source with
    | Some view -> view
    | None -> invalid "view %d is used before it is passed" source
  in
  let element = view.content.element in
  let update change = view.content <- change view.content in
  let index =
    match operation, view.writer with
    | Tracefile.Get, _ -> Some (count r)
    | Set, None -> invalid "the library writes to a consumer's collection"
    | Set, Some library_side ->
      let written = value r ~library_side element in
      update (fun c -> { c with written = Some written });
      None
    | Size, _ -> None
  in
  let results () =
    (match operation, index with
     | Size, _ ->
       let size = count r in
       update (fun c -> { c with size = Some size })
     | Get, Some i ->
       let item = value r ~library_side:true element in
       update (fun c -> { c with items = c.items @ [ i, item ] })
     | _ -> ());
    []
  in
  push r thread ~seq ~results (fun events outcome ->
    (match operation, outcome with
     | Set, Failed _ -> update (fun c -> { c with refused = true })
     | _ -> ());
    events)

and record r (next_record : Tracefile.record) =
  let on thread open_ =
    r.thread <- thread;
    open_ thread
  in
  match next_record with
  | Call { seq; thread; symbol } -> on thread (fun t -> call r t seq symbol)
  | Callback { seq; thread; callee } -> on thread (fun t -> callback r t seq callee)
  | Accessor { seq; thread; source; operation } ->
    on thread (fun t -> access r t seq source operation)
  | Done { seq } ->
    (match thread_of r seq with
     | Some thread -> finish r thread (fun frame -> Returned (frame.results ()))
     | None -> invalid "call %d ends out of order" seq)
  | Failure { seq; kind; type_name; message; _ } ->
    (* A callback's result is recorded before the library has accepted it. *)
    Option.iter
      (fun thread -> finish r thread (fun _ -> Failed { kind; type_name; message }))
      (thread_of r seq)
  | Release { object_id } -> emit r r.thread [ Release object_id ]
  | _ -> invalid "a value outside any call"
;;

let symbols g =
  let api = Graph.root g in
  let table = Hashtbl.create 64 in
  let add f = Hashtbl.replace table (Function.export_symbol f) f in
  List.iter add (Api.functions api);
  List.iter
    (fun c ->
       List.iter add (Class.ctors c);
       List.iter add (Class.methods c);
       List.iter add (Class.accessors c))
    (Api.classes api);
  table
;;

let read g ~gad_hash records =
  let r =
    { records
    ; position = 0
    ; symbols = symbols g
    ; functions = Hashtbl.create 16
    ; views = Hashtbl.create 16
    ; stacks = Hashtbl.create 4
    ; thread = 0
    ; top = []
    }
  in
  let rec read_all () =
    match r.records with
    | [] ->
      if Hashtbl.fold (fun _ frames open_ -> open_ || frames <> []) r.stacks false
      then invalid "the trace ends in the middle of a call"
    | _ :: _ ->
      record r (next r);
      read_all ()
  in
  let library =
    try
      match next r with
      | Header h when h.gad_hash = gad_hash ->
        read_all ();
        h.library
      | Header _ -> invalid "the trace was recorded from a different GAD"
      | _ -> invalid "the trace has no header"
    with
    | Invalid message -> invalid "record %d: %s" r.position message
  in
  let events = List.rev r.top in
  (* A stub counts the calls made of it as the replay makes them. Calls are replayed one at a time in the
     order they ended, so that is not the order they began in where threads overlapped. *)
  let invoked = Hashtbl.create 16 in
  let rec collect = function
    | Call c -> List.iter collect c.events
    | Invoke i ->
      Hashtbl.add invoked i.callee i;
      List.iter collect i.events
    | Retain _ | Release _ -> ()
  in
  List.iter collect events;
  let invocations =
    Hashtbl.fold
      (fun id f found ->
         if f.library_side then found else (id, List.rev (Hashtbl.find_all invoked id)) :: found)
      r.functions
      []
    |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
  in
  { library
  ; events
  ; from_library =
      (fun id ->
        match Hashtbl.find_opt r.functions id with
        | Some f -> f.library_side
        | None -> false)
  ; invocations
  ; collection = (fun id -> (Hashtbl.find r.views id).content)
  }
;;
