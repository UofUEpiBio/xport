let get = function
  | Ok g -> g
  | Error es -> failwith (String.concat "; " es)
;;

let graph ?(library = "toy") ?classes functions = get (Gad.Build.api ~library ?classes functions)

let output ?options g =
  match Xport_backend_r.generate ?options g with
  | Ok o -> o
  | Error e -> failwith e
;;

let file ?options g name = List.assoc name (output ?options g).files
let shim ?options g = file ?options g "src/toy_shim.c"

let contains text needle =
  let n = String.length needle in
  let rec at i = i + n <= String.length text && (String.sub text i n = needle || at (i + 1)) in
  at 0
;;

let helpers ty =
  let open Gad.Build in
  let g = graph [ fn "f" ~ret:ty [ param "x" ty ] ] in
  let types =
    List.filter
      (fun t ->
         match Xport_backend_common.Kinds.kind t with
         | Scalar _ -> false
         | _ -> true)
      (Gad.Api.types (Gad.Graph.root g))
  in
  let b = Buffer.create 512 in
  Xport_backend_r.Target.emit b ~s3_class:(fun _ -> None) ~classes:[] types;
  Buffer.contents b
;;
