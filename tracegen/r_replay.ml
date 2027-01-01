open Gad
open Trace_tree
module R = Lang.R
module Backend = Xport_backend_r
module Kinds = Backend.Kinds
module Call_plan = Xport_backend_common.Call_plan

let invalid fmt = Printf.ksprintf (fun message -> raise (Invalid message)) fmt
let call = R.call
let id name = R.Id name
let null = R.Lit "NULL"
let handle_var n = id ("h" ^ string_of_int n)

(* How the bindings expose an export symbol. *)
type target =
  | Free of string
  | Construct of string
  | Method of string
  | Field_read of string
  | Field_write of string

let targets g =
  let selected = Backend.Select.run Backend.Profile.profile Backend.naming g in
  let table = Hashtbl.create 64 in
  let add f target = Hashtbl.replace table (Function.export_symbol f) target in
  List.iter (fun f -> add f (Free (Backend.Names.r_function f))) selected.functions;
  List.iter
    (fun (k : Backend.Select.klass) ->
       List.iter (fun f -> add f (Construct (Backend.Names.r_class k.cls))) k.ctors;
       List.iter (fun f -> add f (Method (Function.name f))) k.methods;
       List.iter
         (fun f ->
            add
              f
              (match Function.kind f with
               | Setter _ -> Field_write (Function.name f)
               | _ -> Field_read (Function.name f)))
         k.accessors)
    selected.classes;
  table
;;

type context =
  { trace : Trace_tree.t
  ; targets : (string, target) Hashtbl.t
  ; in_stub : bool
  }

let function_var c n = id ((if c.trace.from_library n then "f" else "cb") ^ string_of_int n)

let assign c target value =
  if c.in_stub then R.Super_assign (target, value) else R.Assign (target, value)
;;

let native dtype = (Backend.Marshal.result dtype).native

let na ty =
  match Kinds.kind ty with
  | Scalar d ->
    (match native d with
     | Logical -> R.Lit "NA"
     | Int32 -> R.Lit "NA_integer_"
     | Float64 -> R.Lit "NA_real_")
  | String | Enum _ -> R.Lit "NA_character_"
  | _ -> null
;;

let float_literal f =
  if Float.is_nan f
  then
    if
      (* R marks its own NA by the low word of a NaN. *)
      Int64.equal (Int64.logand (Int64.bits_of_float f) 0xFFFF_FFFFL) 1954L
    then "NA_real_"
    else "NaN"
  else if Float.is_integer f && Float.abs f < 1e15
  then Printf.sprintf "%.0f" f
  else if Float.is_finite f
  then (
    (* R reads a decimal exactly only if its digits and power of ten fit a double; hex always. *)
    let short = Printf.sprintf "%.15g" f in
    let exact = Float.abs f >= 1e-7 && Float.abs f <= 1e22 && float_of_string short = f in
    if exact then short else Printf.sprintf "%h" f)
  else if f > 0.
  then "Inf"
  else "-Inf"
;;

let int_literal dtype n =
  match native dtype with
  | Logical -> if Int64.equal n 0L then "FALSE" else "TRUE"
  | Int32 ->
    if Int64.equal n (Int64.of_int32 Int32.min_int) then "NA_integer_" else Printf.sprintf "%LdL" n
  | Float64 -> if dtype = U64 then Printf.sprintf "%Lu" n else Int64.to_string n
;;

let text s =
  if String.contains s '\000' then invalid "R strings cannot hold the NUL byte of %S" s;
  R.Str s
;;

(* R keeps collections of these in atomic vectors, and everything else in lists. *)
let vector element items =
  let empty =
    match Kinds.kind element with
    | Scalar d ->
      Some
        (match native d with
         | Logical -> "logical"
         | Int32 -> "integer"
         | Float64 -> "numeric")
    | String | Enum _ -> Some "character"
    | _ -> None
  in
  match empty, items with
  | None, _ -> call "list" items
  | Some kind, [] -> call kind [ R.Lit "0" ]
  | Some _, [ single ] -> single
  | Some _, items -> call "c" items
;;

(* The elements of a view, or [None] if the trace never says what they are. *)
let elements c view =
  let content = c.trace.collection view in
  let size =
    match content.size with
    | Some size -> Some size
    | None ->
      (match content.items with
       | [] -> None
       | items -> Some (1 + List.fold_left (fun top (i, _) -> max top i) 0 items))
  in
  let element i =
    match List.assoc_opt i content.items, Kinds.kind content.element with
    | Some item, _ -> item
    (* The library did not look, so any value will do. *)
    | None, Scalar Bool -> Bool false
    | None, Scalar ((F32 | F64) as _d) -> Float 0.
    | None, Scalar d -> Int (d, 0L)
    | None, String -> Text ""
    | None, _ -> invalid "element %d of a collection was never read" i
  in
  Option.map (fun size -> content.element, List.init size element) size
;;

let rec expr c value =
  match value with
  | Bool b -> R.Lit (if b then "TRUE" else "FALSE")
  | Int (d, n) -> R.Lit (int_literal d n)
  | Float f -> R.Lit (float_literal f)
  | Text s -> text s
  | Handle 0 | Function 0 -> null
  | Handle n -> handle_var n
  | Function n -> function_var c n
  | View view ->
    (match elements c view with
     | Some (element, items) -> collection c element items
     | None -> vector (c.trace.collection view).element [])
  | Inout (_, value) -> expr c value
  | Absent ty -> na ty
  | Struct fields -> R.Call (id "list", List.map (fun (n, v) -> R.named n (expr c v)) fields)
  | Tuple items -> call "list" (List.map (expr c) items)
  (* R holds a variant as the value of whichever alternative it is. *)
  | Variant (_, value) -> expr c value
  | List (element, items) -> collection c element items
  | Tensor (dtype, shape, items) ->
    let items = List.map (expr c) items in
    let flat =
      match items with
      | [] ->
        call
          (match native dtype with
           | Logical -> "logical"
           | Int32 -> "integer"
           | Float64 -> "numeric")
          [ R.Lit "0" ]
      | [ single ] -> single
      | items -> call "c" items
    in
    let extent n = R.Lit (Printf.sprintf "%dL" n) in
    (match shape with
     | [ _ ] -> flat
     | [ rows; _ ] ->
       R.Call
         (id "matrix", [ R.arg flat; R.named "nrow" (extent rows); R.named "byrow" (R.Lit "TRUE") ])
     | shape -> call "aperm" [ call "array" [ flat; call "c" (List.rev_map extent shape) ] ])

(* R returns equally long rows of atomic values as one matrix. *)
and collection c element items =
  let row = function
    | Tensor (_, _, values) | List (_, values) -> Some values
    | View view -> Option.map snd (elements c view)
    | _ -> None
  in
  let atomic ty =
    match Kinds.kind ty with
    | Scalar _ | String | Enum _ -> true
    | _ -> false
  in
  let rows =
    match Kinds.kind element with
    | Array (inner, _) when atomic inner -> List.filter_map row items
    | _ -> []
  in
  match Kinds.kind element, rows with
  | Array (inner, _), first :: _
    when List.length rows = List.length items
         && List.for_all (fun r -> List.length r = List.length first) rows ->
    let flat = vector inner (List.map (expr c) (List.concat rows)) in
    let count = R.Lit (Printf.sprintf "%dL" (List.length rows)) in
    R.Call (id "matrix", [ R.arg flat; R.named "nrow" count; R.named "byrow" (R.Lit "TRUE") ])
  | _ -> vector element (List.map (expr c) items)
;;

(* Whether a value can be written out whole, with nothing to bind or skip. *)
let rec literal c = function
  | Handle n | Function n -> n = 0
  | View view ->
    (match elements c view with
     | Some (_, items) -> List.for_all (literal c) items
     | None -> false)
  | Inout (_, value) | Variant (_, value) -> literal c value
  | Struct fields -> List.for_all (fun (_, v) -> literal c v) fields
  | Tuple items | List (_, items) -> List.for_all (literal c) items
  | Bool _ | Int _ | Float _ | Text _ | Absent _ | Tensor _ -> true
;;

(* Statements that compare [actual] with what was recorded, and name the handles in it. *)
let rec check c actual value ~where =
  let same expected = [ call "xp_same" [ actual; expected; R.Str where ] ] in
  let parts children =
    let length = R.Lit (string_of_int (List.length children)) in
    call "xp_length" [ actual; length; R.Str where ]
    :: List.concat_map (fun (part, v) -> check c part v ~where) children
  in
  let at i = R.Index (actual, R.Lit (string_of_int (i + 1))) in
  if literal c value
  then same (expr c value)
  else (
    match value with
    | Handle n -> [ assign c (handle_var n) actual ]
    | Function n -> [ assign c (function_var c n) actual ]
    | View view ->
      (match elements c view with
       | Some (_, items) -> parts (List.mapi (fun i v -> at i, v) items)
       | None -> [])
    | Inout (_, value) -> check c actual value ~where
    | Struct fields -> parts (List.map (fun (n, v) -> R.Dollar (actual, n), v) fields)
    | Tuple items | List (_, items) -> parts (List.mapi (fun i v -> at i, v) items)
    | Variant (_, value) -> check c actual value ~where
    | Bool _ | Int _ | Float _ | Text _ | Absent _ | Tensor _ -> same (expr c value))
;;

let kind_name = function
  | 1 -> "exception"
  | 2 -> "invalid_argument"
  | 3 -> "null_deref"
  | 4 -> "wrong_type"
  | 5 -> "unsupported"
  | 6 -> "constraint"
  | 7 -> "result_constraint"
  | _ -> "error"
;;

let expect_failure expression (f : failure) ~where =
  call
    "xp_fails"
    [ expression; R.Str (kind_name f.kind); text f.type_name; text f.message; R.Str where ]
;;

(* Checks the labelled results of [expression], which returns a list of them if there are outputs. *)
let results c expression ~seq ~where ~listed labelled =
  match labelled with
  | [] -> [ expression ]
  | [ (_, value) ] when not listed ->
    (match value with
     | Handle n when n <> 0 -> [ assign c (handle_var n) expression ]
     | Function n when n <> 0 -> [ assign c (function_var c n) expression ]
     | value when literal c value -> check c expression value ~where
     | value ->
       let res = id (Printf.sprintf "res%d" seq) in
       R.Assign (res, expression) :: check c res value ~where)
  | labelled ->
    let res = id (Printf.sprintf "res%d" seq) in
    R.Assign (res, expression)
    :: List.concat_map (fun (label, v) -> check c (R.Dollar (res, label)) v ~where) labelled
;;

let override_prefix = ".override."

let constructor c class_name (f : Function.t) args =
  let formals = List.map (fun (p : param) -> p.name) (Backend.Overload.formals f) in
  let overrides, positional =
    List.combine formals args
    |> List.partition (fun (name, _) -> String.starts_with ~prefix:override_prefix name)
  in
  let given =
    List.filter_map
      (fun (name, value) ->
         let skip = String.length override_prefix in
         if value = Function 0
         then None
         else Some (R.named (String.sub name skip (String.length name - skip)) (expr c value)))
      overrides
  in
  let positional = List.map (fun (_, v) -> R.arg (expr c v)) positional in
  R.Call
    ( R.Dollar (id class_name, "new")
    , positional
      @ if Function.name f = "new" then [] else [ R.named ".overrides" (R.Call (id "list", given)) ]
    )
;;

let call_statements c (k : call) =
  let symbol = Function.export_symbol k.func in
  let where = Printf.sprintf "call %d, %s" k.seq symbol in
  let target =
    match Hashtbl.find_opt c.targets symbol with
    | Some target -> target
    | None -> invalid "the R bindings do not expose %s" symbol
  in
  let receiver () =
    match k.receiver with
    | Some n -> handle_var n
    | None -> invalid "%s was recorded without a receiver" symbol
  in
  let args () = List.map (expr c) k.args in
  let expression =
    match target with
    | Free name -> call name (args ())
    | Construct name -> constructor c name k.func k.args
    | Method name -> R.Call (R.Dollar (receiver (), name), List.map R.arg (args ()))
    | Field_read name -> R.Dollar (receiver (), name)
    | Field_write name ->
      (match args () with
       | [ value ] -> R.Assign (R.Dollar (receiver (), name), value)
       | _ -> invalid "%s does not take one value" symbol)
  in
  match k.outcome with
  | Failed f -> [ expect_failure expression f ~where ]
  | Returned values ->
    let outputs =
      List.filter_map
        (fun (p : param) -> if Call_plan.gives_output p then Some p.name else None)
        (Function.params k.func)
    in
    let labels =
      (if Call_plan.is_unit (Function.ret k.func).ty then [] else [ "result" ]) @ outputs
    in
    results c expression ~seq:k.seq ~where ~listed:(outputs <> []) (List.combine labels values)
;;

let release n = call "xp_release" [ R.Str ("h" ^ string_of_int n) ]

(* What each writable argument of a callback holds once it has run, by position. *)
let writes c args =
  List.concat
    (List.mapi
       (fun a value ->
          match value with
          | Inout (view, before) ->
            [ a, Option.value ~default:before (c.trace.collection view).written ]
          | _ -> [])
       args)
;;

let rec statements c (events : event list) =
  List.concat_map
    (function
      | Call k -> call_statements c k @ statements c k.events
      (* A call of a consumer's function is replayed by its stub. *)
      | Invoke i when c.trace.from_library i.callee ->
        library_invocation c i @ statements c i.events
      | Invoke _ -> []
      | Retain { handle; retained } -> [ assign c (handle_var retained) (handle_var handle) ]
      | Release n -> [ release n ])
    events

(* A call of a function the library returned. *)
and library_invocation c (i : invoke) =
  let where = Printf.sprintf "call %d of function %d" i.seq i.callee in
  let expression = call ("f" ^ string_of_int i.callee) (List.map (expr c) i.args) in
  match i.outcome with
  | Failed f -> [ expect_failure expression f ~where ]
  | Returned values ->
    let updates = writes c i.args in
    let labelled =
      List.map (fun v -> "result", v) values
      @ List.map (fun (a, value) -> "arg" ^ string_of_int (a + 1), value) updates
    in
    results c expression ~seq:i.seq ~where ~listed:(updates <> []) labelled
;;

(* What a stub does the [n]th time it is called. *)
let stub_call c name n (i : invoke) =
  let c = { c with in_stub = true } in
  let formals = List.mapi (fun a _ -> "a" ^ string_of_int (a + 1)) i.args in
  let where = Printf.sprintf "%s, call %d" name n in
  let checks =
    List.concat
      (List.map2
         (fun formal value ->
            check c (id formal) value ~where:(Printf.sprintf "%s, argument %s" where formal))
         formals
         i.args)
  in
  (* A result with writable arguments is a list naming each of them. *)
  let updates =
    List.map
      (fun (a, value) ->
         let n = string_of_int (a + 1) in
         (* An argument left alone goes back as it came, handles and all. *)
         let unchanged =
           match List.nth i.args a with
           | Inout (view, _) -> (c.trace.collection view).written = None
           | _ -> false
         in
         R.named ("arg" ^ n) (if unchanged then id ("a" ^ n) else expr c value))
      (writes c i.args)
  in
  (* The stub didn't raise if the library refused what it wrote back: it has to write it again. *)
  let refused =
    Call_plan.is_unit i.ret
    && List.exists
         (function
           | Inout (view, _) -> (c.trace.collection view).refused
           | _ -> false)
         i.args
  in
  let answer =
    match i.outcome with
    | Failed _ when refused -> R.Call (id "list", updates)
    | Failed f -> call "stop" [ text f.message ]
    | Returned values ->
      let result = List.map (expr c) values in
      (match result, updates with
       | [], [] -> null
       | [ result ], [] -> result
       | result, updates -> R.Call (id "list", List.map (R.named "result") result @ updates))
  in
  R.Fun (List.map (fun f -> f, None) formals, checks @ statements c i.events @ [ answer ])
;;

let stub c (function_id, invocations) =
  let name = "cb" ^ string_of_int function_id in
  R.Assign
    ( id name
    , call "xp_stub" (R.Str name :: List.mapi (fun n i -> stub_call c name (n + 1) i) invocations)
    )
;;

let generate g (trace : Trace_tree.t) =
  let c = { trace; targets = targets g; in_stub = false } in
  let print items = List.map (fun e -> R.print e ^ "\n") items in
  String.concat
    ""
    ([ "# Generated by tracegen. Load the " ^ trace.library ^ " bindings, then run this.\n\n"
     ; Replay_runtime.r
     ; "\n"
     ]
     @ print (List.map (stub c) trace.invocations)
     @ print (statements c trace.events)
     @ print [ call "xp_finish" [] ])
;;
