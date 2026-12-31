open Gad_schema

type ty =
  | Unit
  | Scalar of dtype
  | Str
  | Enum of string * (string * int) list
  | Struct of string * (string * ty) list
  | Handle of string
  | Optional of ty
  | Pointer of ty * indirection
  | Variant of ty list
  | Tuple of ty list
  | Callback of ty * ty list
  | Inout of ty

type access =
  { own : ownership
  ; writable : bool
  ; nullable : bool
  }

let by_value = { own = Owned; writable = false; nullable = false }

type param =
  { name : string
  ; ty : ty
  ; access : access
  ; dir : direction
  ; invocation : invocation option
  }

let param ?(access = by_value) ?(dir = In) ?invocation name ty =
  { name; ty; access; dir; invocation }
;;

type fn =
  { name : string
  ; scope : string list
  ; export_symbol : string
  ; params : param list
  ; ret : ty
  ; ret_access : access
  ; throws : string list
  }

let fn ?(scope = []) ?(ret = Unit) ?(throws = []) name params =
  { name
  ; scope
  ; export_symbol = "s_" ^ String.concat "_" (scope @ [ name ])
  ; params
  ; ret
  ; ret_access = by_value
  ; throws
  }
;;

type cls =
  { cname : string
  ; cscope : string list
  ; copyable : bool
  ; ctors : fn list
  ; methods : (fn * bool) list
  ; accessors : (fn * [ `Getter | `Setter ]) list
  }

let cls ?(scope = []) ?(copyable = true) cname =
  { cname; cscope = scope; copyable; ctors = []; methods = []; accessors = [] }
;;

type api =
  { classes : cls list
  ; functions : fn list
  }

let origin source_name =
  { decided_by = Inferred; reason = "built by Gad.Build"; source_name; loc = ""; doc = "" }
;;

let fact = { by = Inferred; because = "built by Gad.Build" }

let api ~library ?(classes = []) functions =
  let b = Builder.create () in
  let root = Builder.declare_api b in
  let class_handles = List.map (fun c -> c.cname, Builder.declare_class b) classes in
  let class_handle name =
    match List.assoc_opt name class_handles with
    | Some h -> h
    | None -> failwith ("Gad.Build: no class " ^ name)
  in
  let types = Hashtbl.create 8
  and type_order = ref [] in
  let enums = Hashtbl.create 4
  and enum_order = ref [] in
  let structs = Hashtbl.create 4
  and struct_order = ref [] in
  let counters = Hashtbl.create 4 in
  let counted prefix =
    let n = Option.value ~default:0 (Hashtbl.find_opt counters prefix) in
    Hashtbl.replace counters prefix (n + 1);
    Printf.sprintf "xp_%s__%s%d" library prefix n
  in
  let rec intern ty =
    match Hashtbl.find_opt types ty with
    | Some t -> t
    | None ->
      let kind, display, c_name =
        match ty with
        | Unit -> (Unit : type_kind), "void", "void"
        | Scalar d -> (Scalar d : type_kind), Marshal.dtype_name d, Marshal.c_type d
        | Str -> (String : type_kind), "string", "xp_str"
        | Enum (name, es) ->
          let e =
            match Hashtbl.find_opt enums name with
            | Some e -> e
            | None ->
              let e = Builder.declare_enum b in
              Builder.define_enum
                b
                e
                { name
                ; scope = []
                ; enumerators = List.map (fun (name, value) -> { name; value }) es
                ; origin = origin name
                };
              Hashtbl.add enums name e;
              enum_order := e :: !enum_order;
              e
          in
          (Enum e : type_kind), name, "int64_t"
        | Struct (name, fs) ->
          let s =
            match Hashtbl.find_opt structs name with
            | Some s -> s
            | None ->
              let s = Builder.declare_struct b in
              let fields = List.map (fun (name, ty) -> ({ name; ty = intern ty } : field)) fs in
              Builder.define_struct b s { name; scope = []; fields; origin = origin name };
              Hashtbl.add structs name s;
              struct_order := s :: !struct_order;
              s
          in
          (Struct s : type_kind), name, Printf.sprintf "xp_%s__%s" library name
        | Handle name -> (Handle (class_handle name) : type_kind), name, "xp_handle"
        | Optional t -> (Optional (intern t) : type_kind), "optional", counted "opt"
        | Pointer (t, i) ->
          let c_name =
            match i.extent with
            | One -> counted "opt"
            | _ -> "xp_array"
          in
          (Pointer (intern t, i) : type_kind), "pointer", c_name
        | Inout t ->
          let writable : indirection =
            { extent = One
            ; nullable = false
            ; writable = true
            ; lifetime = Call
            ; aliasing = Unique
            ; why = { by = Inferred; because = "a writable callback argument" }
            }
          in
          (Pointer (intern t, writable) : type_kind), "inout", "xp_callback_inout"
        | Variant ts -> (Variant (List.map intern ts) : type_kind), "variant", counted "var"
        | Tuple ts -> (Tuple (List.map intern ts) : type_kind), "tuple", counted "tup"
        | Callback (ret, ps) ->
          (Callback (intern ret, List.map intern ps) : type_kind), "callable", "xp_callback"
      in
      let t = Builder.declare_type b in
      Builder.define_type b t { kind; display; c_name };
      Hashtbl.add types ty t;
      type_order := t :: !type_order;
      t
  in
  let use ?invocation ty (a : access) : type_use =
    { ty = intern ty
    ; access = { own = a.own; writable = a.writable; nullable = a.nullable }
    ; why = fact
    ; layout = None
    ; constraints = []
    ; invocation
    }
  in
  let define_fn ?(kind = Free) ~self (f : fn) =
    let h = Builder.declare_function b in
    let params =
      (match self with
       | Some p -> [ p ]
       | None -> [])
      @ f.params
    in
    Builder.define_function
      b
      h
      { name = f.name
      ; scope = f.scope
      ; export_symbol = f.export_symbol
      ; kind
      ; params =
          List.map
            (fun (p : param) ->
               ({ name = p.name; ty = use ?invocation:p.invocation p.ty p.access; dir = p.dir }
                : Gad_schema.param))
            params
      ; ret = use f.ret f.ret_access
      ; throws = f.throws
      ; origin = origin (String.concat "::" (f.scope @ [ f.name ]))
      };
    h
  in
  let class_nodes =
    List.map
      (fun c ->
         let me = class_handle c.cname in
         let self writable =
           Some
             ({ name = "self"
              ; ty = Handle c.cname
              ; access = { own = Borrowed Self; writable; nullable = false }
              ; dir = In
              ; invocation = None
              }
              : param)
         in
         let sym what = Printf.sprintf "xp_%s__%s__%s" library c.cname what in
         let member ?(prefix = "") kind writable (f : fn) =
           define_fn
             ~kind:(kind me)
             ~self:(self writable)
             { f with scope = c.cscope @ [ c.cname ]; export_symbol = sym (prefix ^ f.name) }
         in
         let release =
           define_fn
             ~kind:(Dtor me)
             ~self:(self true)
             { (fn "release" []) with
               scope = c.cscope @ [ c.cname ]
             ; export_symbol = sym "release"
             }
         in
         let ctors =
           List.map
             (fun (f : fn) ->
                define_fn
                  ~kind:(Ctor me)
                  ~self:None
                  { f with
                    scope = c.cscope @ [ c.cname ]
                  ; ret = Handle c.cname
                  ; ret_access = { own = Owned; writable = true; nullable = false }
                  ; export_symbol = sym f.name
                  })
             c.ctors
         in
         let methods =
           List.map (fun ((f : fn), const) -> member (fun x -> Method x) (not const) f) c.methods
         in
         let accessors =
           List.map
             (fun ((f : fn), which) ->
                match which with
                | `Getter -> member ~prefix:"get_" (fun x -> Getter x) false f
                | `Setter -> member ~prefix:"set_" (fun x -> Setter x) true f)
             c.accessors
         in
         Builder.define_class
           b
           me
           { name = c.cname
           ; scope = c.cscope
           ; type_symbol = Printf.sprintf "xp_%s__type_%s" library c.cname
           ; copyable = c.copyable
           ; bases = []
           ; upcasts = []
           ; ctors
           ; release
           ; methods
           ; accessors
           ; origin = origin c.cname
           };
         me)
      classes
  in
  let functions = List.map (define_fn ~self:None) functions in
  Builder.define_api
    b
    root
    { library
    ; export_header = "xp_" ^ library ^ ".h"
    ; types = List.rev !type_order
    ; enums = List.rev !enum_order
    ; structs = List.rev !struct_order
    ; classes = class_nodes
    ; functions
    };
  Builder.finish b ~root
;;
