type operation =
  | Size
  | Get
  | Set
  | Iterate

type record =
  | Header of
      { gad_hash : string
      ; library : string
      }
  | Call of
      { seq : int
      ; thread : int
      ; symbol : string
      }
  | Callback of
      { seq : int
      ; thread : int
      ; callee : int
      }
  | Accessor of
      { seq : int
      ; thread : int
      ; source : int
      ; operation : operation
      }
  | Done of { seq : int }
  | Failure of
      { seq : int
      ; kind : int
      ; type_name : string
      ; message : string
      ; subject : string
      }
  | Release of { object_id : int }
  | Bool of bool
  | Int of int64
  | Uint of int64
  | Float of float
  | Blob of string
  | Array of
      { dtype : int
      ; shape : int array
      ; data : string
      }
  | Count of int
  | Variant of int
  | Handle of
      { object_id : int
      ; class_id : int
      }
  | Function of { callee : int }
  | View of { source : int }

exception Invalid of string

let number : CBOR.Simple.t -> int = function
  | `Int i when i >= 0 -> i
  | _ -> raise (Invalid "expected a non-negative integer")
;;

let bytes : CBOR.Simple.t -> string = function
  | `Bytes s -> s
  | _ -> raise (Invalid "expected bytes")
;;

let wide value =
  let s = bytes value in
  if String.length s <> 8 then raise (Invalid "expected 8 bytes");
  String.get_int64_be s 0
;;

let operation value =
  match Tag.operation_of_int (number value) with
  | Some Tag.Size -> Size
  | Some Tag.Get -> Get
  | Some Tag.Set -> Set
  | Some Tag.Iterate -> Iterate
  | None -> raise (Invalid "unknown operation")
;;

(* The last case names every tag, so that a new one does not compile until it is read. *)
let fields (tag : Tag.t) (values : CBOR.Simple.t list) : record =
  match tag, values with
  | Header, [ gad_hash; `Text library ] -> Header { gad_hash = bytes gad_hash; library }
  | Call, [ seq; thread; `Text symbol ] -> Call { seq = number seq; thread = number thread; symbol }
  | Callback, [ seq; thread; callee ] ->
    Callback { seq = number seq; thread = number thread; callee = number callee }
  | Accessor, [ seq; thread; source; op ] ->
    Accessor
      { seq = number seq; thread = number thread; source = number source; operation = operation op }
  | Done, [ seq ] -> Done { seq = number seq }
  | Failure, [ seq; kind; type_name; message; subject ] ->
    Failure
      { seq = number seq
      ; kind = number kind
      ; type_name = bytes type_name
      ; message = bytes message
      ; subject = bytes subject
      }
  | Release, [ object_id ] -> Release { object_id = number object_id }
  | Bool, [ `Bool b ] -> Bool b
  | Int, [ value ] -> Int (wide value)
  | Uint, [ value ] -> Uint (wide value)
  | Float, [ `Float f ] -> Float f
  | Blob, [ value ] -> Blob (bytes value)
  | Array, [ dtype; `Array shape; data ] ->
    Array { dtype = number dtype; shape = Array.of_list (List.map number shape); data = bytes data }
  | Count, [ length ] -> Count (number length)
  | Variant, [ index ] -> Variant (number index)
  | Handle, [ object_id; class_id ] ->
    Handle { object_id = number object_id; class_id = number class_id }
  | Function, [ callee ] -> Function { callee = number callee }
  | View, [ source ] -> View { source = number source }
  | ( ( Header
      | Call
      | Callback
      | Accessor
      | Done
      | Failure
      | Release
      | Bool
      | Int
      | Uint
      | Float
      | Blob
      | Array
      | Count
      | Variant
      | Handle
      | Function
      | View )
    , _ ) -> raise (Invalid "a record has the wrong fields")
;;

let record : CBOR.Simple.t -> record = function
  | `Array (`Int tag :: values) ->
    (match Tag.of_int tag with
     | Some tag -> fields tag values
     | None -> raise (Invalid (Printf.sprintf "unknown tag %d" tag)))
  | _ -> raise (Invalid "expected a record")
;;

let read source =
  match CBOR.Simple.decode source with
  | `Array records ->
    (try Ok (List.map record records) with
     | Invalid message -> Error message)
  | _ -> Error "expected an array of records"
  | exception CBOR.Error message -> Error message
;;
