(* Value.t as an S-expression, via sexplib. An S-expression has only atoms and lists, so a bare atom is
   a number, true, false or null, and strings carry a tag: (s "text"), (b "hex") for bytes. A list is a list. *)
module S = Sexplib0.Sexp

let float_to_string f =
  if Float.is_nan f then "nan"
  else if f = Float.infinity then "inf"
  else if f = Float.neg_infinity then "-inf"
  else begin
    let try_prec p = Printf.sprintf "%.*g" p f in
    let s =
      let a = try_prec 15 in
      if float_of_string a = f then a
      else
        let b = try_prec 16 in
        if float_of_string b = f then b else try_prec 17
    in
    if String.exists (fun c -> c = '.' || c = 'e') s then s else s ^ ".0"
  end

let hex s =
  let b = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b

let rec to_sexp (v : Value.t) : S.t =
  match v with
  | Int i -> Atom (Int64.to_string i)
  | Float f -> Atom (float_to_string f)
  | Bool b -> Atom (string_of_bool b)
  | Null -> Atom "null"
  | Str s -> List [ Atom "s"; Atom s ]
  | Bytes s -> List [ Atom "b"; Atom (hex s) ]
  | Arr l -> List (List.map to_sexp l)

exception Bad of string

let bad fmt = Printf.ksprintf (fun m -> raise (Bad m)) fmt

let unhex h =
  if String.length h mod 2 <> 0 then bad "bytes: odd number of hex digits";
  String.init
    (String.length h / 2)
    (fun i ->
      match int_of_string_opt ("0x" ^ String.sub h (2 * i) 2) with
      | Some v -> Char.chr v
      | None -> bad "bytes: bad hex digit")

let atom_value = function
  | "true" -> Value.Bool true
  | "false" -> Value.Bool false
  | "null" -> Value.Null
  | "inf" -> Value.Float Float.infinity
  | "-inf" -> Value.Float Float.neg_infinity
  | "nan" -> Value.Float Float.nan
  | a -> (
      let digits s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s in
      let body =
        if String.length a > 0 && a.[0] = '-' then String.sub a 1 (String.length a - 1) else a
      in
      if digits body then
        match Int64.of_string_opt a with
        | Some i -> Value.Int i
        | None -> bad "integer %s out of range" a
      else
        match float_of_string_opt a with
        | Some f when String.exists (fun c -> c >= '0' && c <= '9') a -> Value.Float f
        | _ -> bad "unknown atom %s" a)

let rec of_sexp_exn (s : S.t) : Value.t =
  match s with
  | Atom a -> atom_value a
  | List [ Atom "s"; Atom x ] -> Str x
  | List [ Atom "b"; Atom h ] -> Bytes (unhex h)
  | List l -> Arr (List.map of_sexp_exn l)

let to_string v = S.to_string (to_sexp v)

let to_string_pretty ?(width = 80) v =
  Sexplib0.Sexp.to_string_hum ~indent:1 (to_sexp v) |> fun s ->
  ignore width;
  s

let of_string s =
  match Sexplib.Sexp.of_string s with
  | sexp -> ( try Ok (of_sexp_exn sexp) with Bad m -> Error ("sexp: " ^ m))
  | exception e -> Error ("sexp: " ^ Printexc.to_string e)
