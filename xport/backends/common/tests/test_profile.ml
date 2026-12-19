open Base_quickcheck
module G = Generator
module Profile = Xport_backend_common.Profile
open G.Let_syntax

let fact : Gad.fact = { by = Inferred; because = "test" }

let class_of ty =
  match Gad.Type.kind ty with
  | Scalar _ -> Some { Profile.id = "number"; description = "a number" }
  | String -> Some { id = "text"; description = "a string" }
  | _ -> None
;;

let permissive =
  { Profile.name = "Toy"
  ; preserves_aliasing = true
  ; observes_retained_writes = true
  ; null_buffers = true
  ; nested_handles = true
  ; nested_callbacks = true
  ; callback_threads = Any
  ; value_class = class_of
  }
;;

let strict =
  { permissive with
    preserves_aliasing = false
  ; observes_retained_writes = false
  ; null_buffers = false
  ; nested_handles = false
  ; nested_callbacks = false
  ; callback_threads = Creating_only "it must run where it was made"
  }
;;

let indirection =
  let%map extent = G.of_list [ Gad.One; Count 3; NulTerminated; FromParam 0 ]
  and nullable = G.bool
  and writable = G.bool
  and lifetime = G.of_list [ Gad.Call; Object; Program ]
  and aliasing = G.of_list [ Gad.Unique; Identity ] in
  { Gad.extent; nullable; writable; lifetime; aliasing; why = fact }
;;

let%test_unit "pointer refusal" =
  Qc.run indirection ~f:(fun i ->
    let needs_aliasing = i.aliasing = Identity
    and needs_writes = i.writable && i.lifetime <> Call
    and needs_null = i.nullable && i.extent <> One in
    let refused = Profile.pointer_problem strict i <> None in
    if refused <> (needs_aliasing || needs_writes || needs_null)
    then failwith "the verdict is not the disjunction of the needs";
    if Profile.pointer_problem permissive i <> None then failwith "a permissive target refused")
;;

let%expect_test "pointer refusal messages" =
  let show i = print_endline (Option.value ~default:"ok" (Profile.pointer_problem strict i)) in
  let base =
    { Gad.extent = One
    ; nullable = false
    ; writable = false
    ; lifetime = Call
    ; aliasing = Unique
    ; why = fact
    }
  in
  show { base with aliasing = Identity };
  show { base with writable = true; lifetime = Object };
  show { base with extent = NulTerminated; nullable = true };
  show base;
  [%expect
    {|
    Toy cannot preserve pointer aliasing: a write through one pointer would have to be visible through the others
    Toy cannot observe a provider's later writes to retained storage
    a buffer is storage and cannot be null in Toy
    ok
    |}]
;;

let types_of_variant alternatives =
  let open Gad.Build in
  match Gad.Type.kind (List.hd (Fixture.types_of (Variant alternatives) |> List.rev)) with
  | Variant ts -> ts
  | _ -> failwith "not a variant"
;;

let%expect_test "variant alternatives" =
  let show alternatives =
    print_endline
      (Option.value ~default:"ok" (Profile.variant_problem strict (types_of_variant alternatives)))
  in
  show [ Scalar I32; Str ];
  show [ Scalar I32; Scalar F64 ];
  show [ Str; Optional Str ];
  [%expect
    {|
    ok
    variant alternatives i32 and f64 are both a number in Toy, so a value cannot choose
    a variant alternative of kind optional cannot be told apart in Toy
    |}]
;;

let%expect_test "off-thread callbacks" =
  let open Gad.Build in
  let invocation context : Gad.invocation =
    { context; why = { by = Config; because = "contract" } }
  in
  let show target invocation =
    let f =
      Fixture.function_of
        "f"
        [ fn "f" [ param ?invocation "visit" (Callback (Unit, [ Scalar I32 ])) ] ]
    in
    print_endline (Option.value ~default:"ok" (Profile.function_problem target f))
  in
  show strict None;
  show strict (Some (invocation AnyThread));
  show permissive (Some (invocation AnyThread));
  [%expect
    {|
    ok
    parameter 'visit': the provider may call it from another thread (stated by config), but it must run where it was made
    ok
    |}]
;;

let%expect_test "function refusal" =
  let open Gad.Build in
  let show f =
    print_endline
      (Option.value
         ~default:"ok"
         (Profile.function_problem permissive (Fixture.function_of "f" [ f ])))
  in
  show (fn "f" [ param ~dir:Out "cb" (Callback (Unit, [])) ]);
  show (fn "f" [ param "a" (Scalar I32); param "a" (Scalar I32) ]);
  show (fn "f" [ param "a" (Scalar I32); param "b" (Scalar I32) ]);
  [%expect
    {|
    callback parameters must be inputs
    two parameters have the same name
    ok
    |}]
;;

let%expect_test "nested handles" =
  let open Gad.Build in
  let c = { (cls "C") with ctors = [ fn "new" [] ] } in
  let g = Fixture.graph ~classes:[ c ] [ fn "f" [ param "x" (Optional (Handle "C")) ] ] in
  let f = List.hd (Gad.Api.functions (Gad.Graph.root g)) in
  List.iter
    (fun target -> print_endline (Option.value ~default:"ok" (Profile.function_problem target f)))
    [ strict; permissive ];
  [%expect
    {|
    a handle must be a direct parameter or result
    ok
    |}]
;;
