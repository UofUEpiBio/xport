open Value

exception Error of Path.t * string
exception Many of string list

let fail path fmt = Printf.ksprintf (fun m -> raise (Error (path, m))) fmt

let int path = function
  | Int i ->
    if Int64.compare i (Int64.of_int max_int) > 0 || Int64.compare i (Int64.of_int min_int) < 0
    then fail path "integer %Ld does not fit in an OCaml int" i
    else Int64.to_int i
  | v -> fail path "expected Int, found %s" (describe v)
;;

let float path = function
  | Float f -> f
  | v -> fail path "expected Float, found %s" (describe v)
;;

let bool path = function
  | Bool b -> b
  | v -> fail path "expected Bool, found %s" (describe v)
;;

let string path = function
  | Str s -> s
  | v -> fail path "expected String, found %s" (describe v)
;;

let bytes path = function
  | Bytes s -> s
  | v -> fail path "expected Bytes, found %s" (describe v)
;;

let list f path = function
  | Arr l -> List.mapi (fun i x -> f (Path.index i path) x) l
  | v -> fail path "expected List, found %s" (describe v)
;;

let option f path = function
  | Null -> Option.None
  | Arr [ x ] -> Option.Some (f (Path.field "some" path) x)
  | v -> fail path "expected Option (null or a one-element list), found %s" (describe v)
;;

let items ~what path n = function
  | Arr l when List.length l = n -> l
  | v -> fail path "expected %s, found %s" what (describe v)
;;

let variant ~name ~count path = function
  | Arr (Int t :: rest) ->
    if Int64.compare t 0L < 0 || Int64.compare t (Int64.of_int count) >= 0
    then fail path "tag %Ld out of range for %s (%d constructors)" t name count
    else Int64.to_int t, rest
  | v ->
    fail path "expected a variant of %s (a list starting with a tag), found %s" name (describe v)
;;

let arity ~ctor ~expected path rest =
  if List.length rest = expected
  then rest
  else fail path "%s expects %d fields, found %d" ctor expected (List.length rest)
;;

let node ~fields path = function
  | Arr (_ :: f) when List.length f = fields -> f
  | Arr (_ :: f) -> fail path "expected %d fields, found %d" fields (List.length f)
  | v -> fail path "expected a node, found %s" (describe v)
;;

let node_tag ~count i = function
  | Arr (Int t :: _) ->
    if Int64.compare t 0L < 0 || Int64.compare t (Int64.of_int count) >= 0
    then
      fail
        (Path.root (Printf.sprintf "node[%d]" i))
        "type tag %Ld out of range (%d node types)"
        t
        count
    else Int64.to_int t
  | v ->
    fail
      (Path.root (Printf.sprintf "node[%d]" i))
      "expected a list starting with a type tag, found %s"
      (describe v)
;;

let node_ref ~tags ~names ~expected path = function
  | Int r ->
    let n = Array.length tags in
    if Int64.compare r 0L < 0 || Int64.compare r (Int64.of_int n) >= 0
    then fail path "ref %Ld out of range (%d nodes)" r n
    else (
      let r = Int64.to_int r in
      if tags.(r) <> expected
      then fail path "ref %d is a %s, expected a %s" r names.(tags.(r)) names.(expected)
      else r)
  | v -> fail path "expected Ref %s, found %s" names.(expected) (describe v)
;;

let document ~schema = function
  | Arr [ Str n; root; Arr nodes ] ->
    if n <> schema
    then fail (Path.root "document") "schema is \"%s\", expected \"%s\"" n schema
    else root, Array.of_list nodes
  | _ -> fail (Path.root "document") "expected (schema root nodes)"
;;
