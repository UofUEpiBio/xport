let get = function
  | Ok g -> g
  | Error es -> failwith (String.concat "; " es)
;;

let graph ?(library = "toy") ?classes functions = get (Gad.Build.api ~library ?classes functions)

let types_of ty =
  let open Gad.Build in
  Gad.Api.types (Gad.Graph.root (graph [ fn "f" ~ret:ty [ param "x" ty ] ]))
;;

let function_of ?(library = "toy") name functions =
  let g = graph ~library functions in
  List.find (fun f -> Gad.Function.name f = name) (Gad.Api.functions (Gad.Graph.root g))
;;
