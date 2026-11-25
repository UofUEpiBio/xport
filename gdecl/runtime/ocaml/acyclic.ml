let cycles ~id ~next nodes =
  let arr = Array.of_list nodes in
  let n = Array.length arr in
  let slot = Hashtbl.create ((2 * n) + 1) in
  Array.iteri (fun i x -> Hashtbl.replace slot (id x) i) arr;
  let succ =
    Array.map (fun x -> List.filter_map (fun s -> Hashtbl.find_opt slot (id s)) (next x)) arr
  in
  let index = Array.make n (-1)
  and low = Array.make n 0
  and on_stack = Array.make n false in
  let stack = ref []
  and counter = ref 0
  and found = ref [] in
  let rec visit v =
    index.(v) <- !counter;
    low.(v) <- !counter;
    incr counter;
    stack := v :: !stack;
    on_stack.(v) <- true;
    List.iter
      (fun w ->
         if index.(w) < 0
         then (
           visit w;
           low.(v) <- min low.(v) low.(w))
         else if on_stack.(w)
         then low.(v) <- min low.(v) index.(w))
      succ.(v);
    if low.(v) = index.(v)
    then (
      let rec pop acc =
        match !stack with
        | w :: rest ->
          stack := rest;
          on_stack.(w) <- false;
          if w = v then w :: acc else pop (w :: acc)
        | [] -> acc
      in
      let scc = List.sort compare (pop []) in
      if List.length scc > 1 || List.mem v succ.(v) then found := scc :: !found)
  in
  for v = 0 to n - 1 do
    if index.(v) < 0 then visit v
  done;
  List.concat_map
    (fun scc ->
       let members = List.map (fun i -> arr.(i)) scc in
       List.map (fun i -> arr.(i), members) scc)
    (List.sort compare !found)
;;

let messages ~type_name ~field ~id ~next nodes =
  List.map
    (fun (n, scc) ->
       let me = id n in
       let others =
         List.filter_map
           (fun m ->
              let i = id m in
              if i = me then None else Some (Printf.sprintf "%s#%d" type_name i))
           scc
       in
       let msg = Printf.sprintf "%s#%d: cycle through field %s" type_name me field in
       if others = []
       then msg
       else Printf.sprintf "%s (together with %s)" msg (String.concat ", " others))
    (cycles ~id ~next nodes)
;;
