(* A node reference in generated OCaml: an id plus a lazily built body. Records that mention
   other nodes hold handles, so cyclic graphs are plain immutable data. *)
exception Undefined of int

type 'a t = { id : int; body : 'a Lazy.t; is_defined : unit -> bool; define : 'a -> unit }

let id h = h.id
let force h = Lazy.force h.body

let make ~id f =
  {
    id;
    body = Lazy.from_fun f;
    is_defined = (fun () -> true);
    define = (fun _ -> invalid_arg (Printf.sprintf "node %d is already defined" id));
  }

(* Declared now, defined later (the builder). Forcing before [define] raises [Undefined]. *)
let pending ~id =
  let cell = ref Option.None in
  {
    id;
    body = lazy (match !cell with Option.Some v -> v | Option.None -> raise (Undefined id));
    is_defined = (fun () -> match !cell with Option.Some _ -> true | Option.None -> false);
    define =
      (fun v ->
        match !cell with
        | Option.Some _ -> invalid_arg (Printf.sprintf "node %d is already defined" id)
        | Option.None -> cell := Option.Some v);
  }

let define h v = h.define v
let is_defined h = h.is_defined ()
let equal a b = a.id = b.id
let compare a b = Int.compare a.id b.id
let hash h = Hashtbl.hash h.id
