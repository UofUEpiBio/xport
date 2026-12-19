open Gad

type rank =
  | Exact
  | Widened
  | Checked
  | Impossible

let rank : Marshal.cell -> rank = function
  | Identity -> Exact
  | Widen -> Widened
  | Check_int _ | Float_to_int _ | Check_float32 -> Checked
  | Reject -> Impossible
;;

let groups key members =
  let by_name = Hashtbl.create 16 in
  let order =
    List.fold_left
      (fun order f ->
         let name = key f in
         let previous = Hashtbl.find_opt by_name name in
         Hashtbl.replace by_name name (f :: Option.value ~default:[] previous);
         if Option.is_none previous then name :: order else order)
      []
      members
  in
  List.rev_map (fun name -> List.rev (Hashtbl.find by_name name)) order
;;

let formals f =
  let params = Function.params f in
  let params = if Call_plan.has_receiver f then List.tl params else params in
  List.filter Call_plan.takes_input params
;;

let receiver_writable f =
  let (self : param) = List.hd (Function.params f) in
  self.ty.access.writable
;;

let same_inputs a b =
  let same (x : param) (y : param) =
    x.name = y.name && Type.equal x.ty.ty y.ty.ty && x.ty.access = y.ty.access
  in
  let left = formals a
  and right = formals b in
  List.length left = List.length right && List.for_all2 same left right
;;

let receiver_rank ~candidates f =
  if receiver_writable f
  then 1
  else if List.exists (fun other -> receiver_writable other && same_inputs f other) candidates
  then -1
  else 0
;;
