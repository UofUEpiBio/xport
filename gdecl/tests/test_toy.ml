open Toy

let meta =
  { note = Option.Some "n"
  ; scale = 1.5
  ; blob = "\x00\xff"
  ; pt = 3, "p"
  ; pair = { first = 1; second = true }
  }
;;

let build ?(self_base = false) ?(two_cycle = false) () =
  let b = Builder.create () in
  let api = Builder.declare_api b in
  let a = Builder.declare_class b
  and c = Builder.declare_class b in
  let f = Builder.declare_func b
  and g = Builder.declare_func b in
  Builder.define_class
    b
    a
    { name = "A"
    ; bases = (if self_base then [ a ] else if two_cycle then [ c ] else [])
    ; methods = [ f ]
    ; meta
    };
  Builder.define_class b c { name = "B"; bases = [ a ]; methods = [ g ]; meta };
  Builder.define_func
    b
    f
    { name = "f"
    ; owner = a
    ; ret = Option.Some c
    ; shape = Strided { shape = [ Fixed 3; Dynamic ]; offset = 0 }
    ; arity = 1
    };
  Builder.define_func
    b
    g
    { name = "g"; owner = c; ret = Option.None; shape = Accessor f; arity = 2 };
  Builder.define_api b api { classes = [ a; c ]; funcs = [ f; g ] };
  Builder.finish b ~root:api
;;

let errs = function
  | Result.Ok _ -> print_endline "ok"
  | Result.Error l -> List.iter print_endline l
;;

let%expect_test "a valid cyclic graph builds and reads back through accessors" =
  match build () with
  | Result.Error l -> List.iter print_endline l
  | Result.Ok g ->
    let api = Graph.root g in
    let c = List.nth (Api.classes api) 1 in
    let f = List.hd (Api.funcs api) in
    Printf.printf
      "%s base=%s method=%s owner=%s ret=%s\n"
      (Class.name c)
      (Class.name (List.hd (Class.bases c)))
      (Func.name (List.hd (Class.methods c)))
      (Class.name (Func.owner (List.hd (Class.methods c))))
      (match Func.ret f with
       | Option.Some r -> Class.name r
       | Option.None -> "-");
    Printf.printf "cycle: %b\n" (Class.equal (Func.owner f) (List.hd (Api.classes api)));
    print_endline (Graph.to_sexp g);
    [%expect
      {|
        B base=A method=g owner=B ret=B
        cycle: true
        ((s Toy) 4
         ((0 (s A) () (2) (((s n)) 1.5 (b 00ff) (3 (s p)) (1 true)))
          (0 (s B) (0) (3) (((s n)) 1.5 (b 00ff) (3 (s p)) (1 true)))
          (1 (s f) 0 (1) (0 ((0 3) (1)) 0) 1) (1 (s g) 1 null (1 2) 2)
          (2 (0 1) (2 3))))
        |}]
;;

let%expect_test "sexp and cbor round trips are identical" =
  match build () with
  | Result.Error _ -> assert false
  | Result.Ok g ->
    let sx = Graph.to_sexp g
    and cb = Graph.to_cbor g in
    let g1 = Result.get_ok (Graph.of_sexp sx)
    and g2 = Result.get_ok (Graph.of_cbor cb) in
    Printf.printf
      "%b %b %b\n"
      (Graph.to_sexp g1 = sx)
      (Graph.to_cbor g2 = cb)
      (Graph.to_sexp g2 = sx);
    [%expect {| true true true |}]
;;

let%expect_test "acyclic fires at build" =
  errs (build ~self_base:true ());
  errs (build ~two_cycle:true ());
  [%expect
    {|
    Class#1: cycle through field bases
    Class#1: cycle through field bases (together with Class#2)
    Class#2: cycle through field bases (together with Class#1)
    |}]
;;

let%expect_test "a cyclic document loaded from text is rejected the same way" =
  errs
    (Graph.of_sexp
       {|((s Toy) 1 ((0 (s A) (0) () (null 1.5 (b 00) (3 (s p)) (1 true))) (2 (0) ())))|});
  [%expect {| Class#0: cycle through field bases |}]
;;

let%expect_test "builder errors" =
  let b = Builder.create () in
  let api = Builder.declare_api b in
  let c = Builder.declare_class b in
  Builder.define_api b api { classes = [ c ]; funcs = [] };
  errs (Builder.finish b ~root:api);
  (try Builder.define_api b api { classes = []; funcs = [] } with
   | Invalid_argument m -> print_endline m);
  [%expect
    {|
    Class#1: declared but never defined
    node 0 is already defined
    |}]
;;

let%expect_test "load errors are located" =
  let load s = errs (Graph.of_sexp s) in
  load {|((s Toy) 0 ((2 (1) ())))|};
  load {|((s Other) 0 ())|};
  load {|((s Toy) 5 ())|};
  load {|((s Toy) 0 ((9)))|};
  load {|((s Toy) 1 ((2 (0) ()) (2 (0) ())))|};
  load {|((s Toy) 0 ((2 (7) (0))))|};
  load {|((s Toy) 1 ((0 (s A) () () (null 1.5 (b 00) (3 (s p)) (1 true) (2))) (2 (0) ())))|};
  load {|((s Toy) 1 ((0 (s A) () () (null 1.5 (b 00) (3 (s p)) (1 7))) (2 (0) ())))|};
  load
    {|((s Toy) 3 ((0 (s A) () () (null 1.5 (b 00) (3 (s p)) (1 7))) (0 (s B) (9) () (null 1.5 (b 00) (3 (s p)) (1 true))) (0 (s C) () () (null 1.5 (b 00) (3 (s p)) (1 true))) (2 (0 1 2) ())))|};
  [%expect
    {|
    Api#0.classes[0]: ref 1 out of range (1 nodes)
    document: schema is "Other", expected "Toy"
    root: ref 5 out of range (0 nodes)
    node[0]: type tag 9 out of range (3 node types)
    Api#0.classes[0]: ref 0 is a Api, expected a Class
    Api#1.classes[0]: ref 0 is a Api, expected a Class
    Api#0.classes[0]: ref 7 out of range (1 nodes)
    Class#0.meta: expected record of 5 fields, found list of 6
    Class#0.meta.pair.second: expected Bool, found int
    Class#0.meta.pair.second: expected Bool, found int
    Class#1.bases[0]: ref 9 out of range (4 nodes)
    |}]
;;
