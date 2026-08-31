(* Value.t as CBOR, via the opam `cbor` package. The package's integers are OCaml's 63-bit [int],
   so an Int outside that range is an encode error (the typed OCaml layer has the same limit).
   Option's Some is a one-element array, so nested options stay distinct. *)

let rec to_cbor (v : Value.t) : CBOR.Simple.t =
  match v with
  | Int i ->
      if Int64.compare i (Int64.of_int max_int) > 0 || Int64.compare i (Int64.of_int min_int) < 0
      then failwith (Printf.sprintf "integer %Ld does not fit in an OCaml int (cbor)" i)
      else `Int (Int64.to_int i)
  | Float f -> `Float f
  | Bool b -> `Bool b
  | Null -> `Null
  | Str s -> `Text s
  | Bytes s -> `Bytes s
  | Arr l -> `Array (List.map to_cbor l)

let rec of_cbor : CBOR.Simple.t -> Value.t = function
  | `Int i -> Int (Int64.of_int i)
  | `Float f -> Float f
  | `Bool b -> Bool b
  | `Null -> Null
  | `Text s -> Str s
  | `Bytes s -> Bytes s
  | `Array l -> Arr (List.map of_cbor l)
  | `Undefined | `Simple _ | `Map _ | `Tag _ ->
      failwith "unsupported CBOR item (undefined, simple, map or tag)"

let to_string v = CBOR.Simple.encode (to_cbor v)

let of_string s =
  match CBOR.Simple.decode s with
  | c -> ( try Ok (of_cbor c) with Failure m -> Error ("cbor: " ^ m))
  | exception e -> Error ("cbor: " ^ Printexc.to_string e)
