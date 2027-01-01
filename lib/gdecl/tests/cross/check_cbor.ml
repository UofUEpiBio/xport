let report = function
  | Ok sexp -> print_endline sexp
  | Error errs ->
    List.iter prerr_endline errs;
    exit 1
;;

let () =
  let data = In_channel.with_open_bin Sys.argv.(2) In_channel.input_all in
  match Sys.argv.(1) with
  | "toy" -> report (Result.map Toy.Graph.to_sexp (Toy.Graph.of_cbor data))
  | "trees" -> report (Result.map Trees.Graph.to_sexp (Trees.Graph.of_cbor data))
  | s -> failwith ("unknown schema " ^ s)
;;
