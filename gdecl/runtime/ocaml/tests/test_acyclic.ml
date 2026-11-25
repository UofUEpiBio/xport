open Base_quickcheck
open Gdecl_rt
module G = Generator
open G.Let_syntax

let graph =
  let%bind n = G.int_uniform_inclusive 1 7 in
  let%map succs =
    G.list_with_length
      ~length:n
      (G.list_with_length ~length:3 (G.int_uniform_inclusive (-1) (n - 1)))
  in
  n, List.map (List.filter (fun x -> x >= 0)) succs
;;

let reach n succs =
  let r = Array.make_matrix n n false in
  List.iteri (fun i l -> List.iter (fun j -> r.(i).(j) <- true) l) succs;
  for k = 0 to n - 1 do
    for i = 0 to n - 1 do
      for j = 0 to n - 1 do
        if r.(i).(k) && r.(k).(j) then r.(i).(j) <- true
      done
    done
  done;
  r
;;

let%expect_test "cycles are the nodes that reach themselves, with their components" =
  Qc.run graph ~f:(fun (n, succs) ->
    let succs_a = Array.of_list succs in
    let got = Acyclic.cycles ~id:Fun.id ~next:(fun i -> succs_a.(i)) (List.init n Fun.id) in
    let r = reach n succs in
    let expected =
      List.filter_map
        (fun i ->
           if r.(i).(i)
           then
             Some (i, List.filter (fun j -> j = i || (r.(i).(j) && r.(j).(i))) (List.init n Fun.id))
           else None)
        (List.init n Fun.id)
    in
    (* the result is grouped by component, so compare by node *)
    if List.sort compare got <> expected then failwith "acyclic disagrees with the reference");
  [%expect {| |}]
;;

let%expect_test "messages name the other nodes of the cycle" =
  let next = function
    | 1 -> [ 2 ]
    | 2 -> [ 3 ]
    | 3 -> [ 1 ]
    | 4 -> [ 4 ]
    | 5 -> [ 1 ]
    | _ -> []
  in
  List.iter
    print_endline
    (Acyclic.messages ~type_name:"Class" ~field:"bases" ~id:Fun.id ~next [ 1; 2; 3; 4; 5; 6 ]);
  [%expect
    {|
    Class#1: cycle through field bases (together with Class#2, Class#3)
    Class#2: cycle through field bases (together with Class#1, Class#3)
    Class#3: cycle through field bases (together with Class#1, Class#2)
    Class#4: cycle through field bases
    |}]
;;

let%expect_test "a long chain neither overflows nor takes quadratic time" =
  let n = 200_000 in
  let open_chain =
    Acyclic.cycles
      ~id:Fun.id
      ~next:(fun i -> if i + 1 < n then [ i + 1 ] else [])
      (List.init n Fun.id)
  in
  let closed = Acyclic.cycles ~id:Fun.id ~next:(fun i -> [ (i + 1) mod n ]) (List.init n Fun.id) in
  Printf.printf "%d %d\n" (List.length open_chain) (List.length closed);
  [%expect {| 0 200000 |}]
;;
