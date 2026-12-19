open Base_quickcheck
module G = Generator
open Gad.Build

let rec value_type depth =
  let leaf =
    G.of_list
      [ Scalar Gad.I8
      ; Scalar Gad.I32
      ; Scalar Gad.F64
      ; Scalar Gad.Bool
      ; Str
      ; Enum ("E", [ "A", 0; "B", 1 ])
      ]
  in
  if depth = 0
  then leaf
  else (
    let inner = value_type (depth - 1) in
    G.union
      [ leaf
      ; G.map inner ~f:(fun t -> Optional t)
      ; G.map (G.list_with_length ~length:2 inner) ~f:(fun ts ->
          let fields = List.mapi (fun i t -> Printf.sprintf "f%d" i, t) ts in
          Struct (Printf.sprintf "S%x" (Hashtbl.hash fields), fields))
      ])
;;

let count text needle =
  let n = String.length needle in
  let rec go i total =
    if i + n > String.length text
    then total
    else if String.sub text i n = needle
    then go (i + n) (total + 1)
    else go (i + 1) total
  in
  go 0 0
;;

let derived ty =
  let g = Fixture.graph [ fn "f" ~ret:ty [ param "x" ty ] ] in
  List.filter
    (fun t ->
       match Xport_backend_common.Kinds.kind t with
       | Scalar _ | String -> false
       | _ -> true)
    (Gad.Api.types (Gad.Graph.root g))
;;

let%test_unit "one reader and writer per type" =
  Qc.run (value_type 2) ~f:(fun ty ->
    let text = Fixture.helpers ty in
    List.iter
      (fun t ->
         let name = Xport_backend_r.Types.helper t in
         if count text (Printf.sprintf "xp_r_arg_%s(SEXP x" name) <> 1
         then failwith ("reader of " ^ name);
         if count text (Printf.sprintf "SEXP\nxp_r_ret_%s(" name) <> 1
         then failwith ("writer of " ^ name))
      (derived ty))
;;

let%test_unit "struct fields" =
  Qc.run (G.int_inclusive 0 5) ~f:(fun n ->
    let fields = List.init n (fun i -> Printf.sprintf "f%d" i, Scalar Gad.F64) in
    let text = Fixture.helpers (Struct ("S", fields)) in
    if count text "xp_r_try_field(x," <> n then failwith "fields read";
    if count text "SET_VECTOR_ELT(out," <> n then failwith "slots set";
    if count text "UNPROTECT(1);" <> 1 then failwith "released once")
;;

let%test_unit "tagged variants" =
  let g = Fixture.graph [ fn "f" [ param "x" (Variant [ Scalar I32; Scalar I16 ]) ] ] in
  assert ((Fixture.output g).warnings = []);
  assert (Fixture.contains (Fixture.shim g) "variant index must be a one-based integer")
;;

let%test_unit "optional NA" =
  assert (Fixture.contains (Fixture.helpers (Optional (Scalar F64))) "xp_r_is_na_scalar(x)");
  assert (
    not (Fixture.contains (Fixture.helpers (Optional (Tuple [ Scalar I32 ]))) "xp_r_is_na_scalar"))
;;
