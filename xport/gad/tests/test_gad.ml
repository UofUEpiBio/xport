open Gad.Build

let get = function
  | Ok g -> g
  | Error es -> failwith (String.concat "; " es)
;;

let toy () =
  Gad.Build.api
    ~library:"toy"
    [ fn "add" ~ret:(Scalar F64) [ param "a" (Scalar F64); param "b" (Scalar F64) ]
    ; fn "count" ~ret:(Scalar I32) []
    ]
;;

let%expect_test "a built GAD as sexp" =
  print_endline (Gad.Graph.to_sexp (get (toy ())));
  [%expect
    {|
    ((s Gad) 4
     ((0 (1 (10)) (s f64) (s double)) (0 (1 (3)) (s i32) (s int32_t))
      (3 (s add) () (s s_add) (0)
       (((s a) (0 ((0) false false) ((0) (s "built by Gad.Build")) null () null)
         (0))
        ((s b) (0 ((0) false false) ((0) (s "built by Gad.Build")) null () null)
         (0)))
       (0 ((0) false false) ((0) (s "built by Gad.Build")) null () null) ()
       ((0) (s "built by Gad.Build") (s add) (s "") (s "")))
      (3 (s count) () (s s_count) (0) ()
       (1 ((0) false false) ((0) (s "built by Gad.Build")) null () null) ()
       ((0) (s "built by Gad.Build") (s count) (s "") (s "")))
      (5 (s toy) (s xp_toy.h) (0 1) () () () (2 3))))
    |}]
;;

let%test "the GAD survives CBOR" =
  let g = get (toy ()) in
  match Gad.Graph.of_cbor (Gad.Graph.to_cbor g) with
  | Ok g' -> Gad.Graph.to_sexp g = Gad.Graph.to_sexp g'
  | Error _ -> false
;;

let%test "types are shared" =
  let g = get (toy ()) in
  List.length (Gad.Api.types (Gad.Graph.root g)) = 2
;;

let counter =
  let c = cls "Counter" in
  { c with
    ctors = [ fn "new" [ param "start" (Scalar I32) ] ]
  ; methods = [ fn "add" ~ret:(Scalar I32) [ param "n" (Scalar I32) ], false ]
  ; accessors = [ fn "count" ~ret:(Scalar I32) [], `Getter ]
  }
;;

let classy () =
  Gad.Build.api ~library:"toy" ~classes:[ counter ] [ fn "make" ~ret:(Handle "Counter") [] ]
;;

let%expect_test "a GAD with a class passes the checks and lists its members" =
  let g = get (classy ()) in
  (match Gad.Check.validate g with
   | Ok () -> print_endline "valid"
   | Error es -> List.iter print_endline es);
  let c = List.hd (Gad.Api.classes (Gad.Graph.root g)) in
  let name f = Gad.Function.name f in
  Printf.printf
    "ctors=%s methods=%s accessors=%s release=%s\n"
    (String.concat "," (List.map name (Gad.Class.ctors c)))
    (String.concat "," (List.map name (Gad.Class.methods c)))
    (String.concat "," (List.map name (Gad.Class.accessors c)))
    (Gad.Function.shim_symbol (Gad.Class.release c));
  let m = List.hd (Gad.Class.methods c) in
  print_endline
    (String.concat "," (List.map (fun (p : Gad.param) -> p.name) (Gad.Function.params m)));
  [%expect
    {|
    valid
    ctors=new methods=add accessors=count release=xp_toy__Counter__release
    self,n
    |}]
;;

(* Gad.Build makes only well-formed members, so each rule is broken by editing the sexp of a good GAD. *)
let broken ~from ~to_ =
  let sexp = Gad.Graph.to_sexp (get (classy ())) in
  let i =
    let rec find i = if String.sub sexp i (String.length from) = from then i else find (i + 1) in
    find 0
  in
  let edited =
    String.sub sexp 0 i
    ^ to_
    ^ String.sub sexp (i + String.length from) (String.length sexp - i - String.length from)
  in
  match Gad.Graph.of_sexp edited with
  | Ok g -> Gad.Check.validate g
  | Error es -> Error es
;;

let%expect_test "the rules a schema cannot state are checked" =
  (match broken ~from:"(s self)" ~to_:"(s me)" with
   | Ok () -> print_endline "accepted"
   | Error es -> List.iter print_endline es);
  [%expect {| Counter::release: the first parameter of a release is called me, not self |}]
;;

let contract ?(extent = Gad.One) () : Gad.indirection =
  { extent
  ; nullable = false
  ; writable = false
  ; lifetime = Call
  ; aliasing = Unique
  ; why = { by = Inferred; because = "test" }
  }
;;

let validate_pointer_api functions =
  match Gad.Build.api ~library:"toy" functions with
  | Ok g ->
    (match Gad.Check.validate g with
     | Ok () -> "valid"
     | Error es -> String.concat "; " es)
  | Error es -> String.concat "; " es
;;

let%expect_test "a pointer's structure is checked" =
  let pointer ?extent () = Pointer (Scalar F32, contract ?extent ()) in
  let show name functions = Printf.printf "%s: %s\n" name (validate_pointer_api functions) in
  show
    "counted by the next parameter"
    [ fn "f" [ param "xs" (pointer ~extent:(FromParam 1) ()); param "n" (Scalar I32) ] ];
  show
    "counted by a float"
    [ fn "f" [ param "xs" (pointer ~extent:(FromParam 1) ()); param "n" (Scalar F64) ] ];
  show "counted by itself" [ fn "f" [ param "xs" (pointer ~extent:(FromParam 0) ()) ] ];
  show
    "counted by an output"
    [ fn "f" [ param "xs" (pointer ~extent:(FromParam 1) ()); param ~dir:Out "n" (Scalar I32) ] ];
  show
    "a result cannot be counted by a parameter"
    [ fn "f" ~ret:(pointer ~extent:(FromParam 0) ()) [ param "n" (Scalar I32) ] ];
  show
    "nested in an optional"
    [ fn "f" [ param "xs" (Optional (pointer ~extent:(FromParam 1) ())) ] ];
  show "an empty count" [ fn "f" [ param "xs" (pointer ~extent:(Count 0) ()) ] ];
  show "a pointer to a pointer" [ fn "f" [ param "xs" (Pointer (pointer (), contract ())) ] ];
  [%expect
    {|
    counted by the next parameter: valid
    counted by a float: f: parameter xs takes its extent from n, which is not an integer input
    counted by itself: f: parameter xs takes its extent from parameter 0, which does not exist or is itself
    counted by an output: f: parameter xs takes its extent from n, which is not an integer input
    a result cannot be counted by a parameter: f: a result cannot take its extent from a parameter
    nested in an optional: optional: an extent taken from a parameter is only valid on a parameter itself
    an empty count: pointer: an element count must be positive
    a pointer to a pointer: pointer: a pointer must refer to a value, not a handle, callable or another pointer
    |}]
;;

let%expect_test "an invocation context belongs to a callable" =
  let invocation : Gad.invocation =
    { context = AnyThread; why = { by = Config; because = "test" } }
  in
  let show name functions = Printf.printf "%s: %s\n" name (validate_pointer_api functions) in
  show "callable" [ fn "f" [ param ~invocation "cb" (Callback (Unit, [ Scalar I32 ])) ] ];
  show "scalar" [ fn "f" [ param ~invocation "x" (Scalar I32) ] ];
  [%expect
    {|
    callable: valid
    scalar: f: parameter x states an invocation context but is not a callable
    |}]
;;
