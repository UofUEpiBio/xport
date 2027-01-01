open Xport_driver
open Xport_frontend
module G = Base_quickcheck.Generator
open G.Let_syntax

let backend = "[backend]\nname = \"r\"\n"
let toml_ok = backend ^ "[library]\nname = \"toy\"\n[input]\nheader = \"inc/toy.h\"\n"
let cwd = "/work"
let config text = Some { Settings.file = "/proj/c.toml"; text }

let resolve ?(text = toml_ok) ?(set = []) () =
  Settings.resolve ~sections:Driver.sections ~cwd ?config:(config text) ~set ()
;;

let ok = function
  | Ok v -> v
  | Error e -> failwith e
;;

let show = function
  | Ok o -> print_string (Settings.describe o)
  | Error e -> print_endline e
;;

let%expect_test
    "defaults, the config and --set layer in that order, and each value remembers where it came \
     from"
  =
  show
    (resolve
       ~text:(toml_ok ^ "flags = [\"-Ivendor\"]\n[output]\nexport_dir = \"s\"\n")
       ~set:[ "output.export_dir=cli_export"; "input.flags+=-DX"; "output.emit_gad=true" ]
       ());
  [%expect
    {|
    library.name = "toy"  # config /proj/c.toml
    input.header = "/proj/inc/toy.h"  # config /proj/c.toml
    input.flags = ["-Ivendor", "-DX"]  # command line
    input.include_roots = ["/proj/inc"]  # default
    input.exclude_namespaces = ["detail", "internal"]  # default
    frontend.name = "cxx"  # default
    frontend.exe = "xport-frontend-cxx"  # default
    frontend.cxx.exception_names = "prefer-hardcoded"  # default
    frontend.cxx.profile = "modern"  # default
    backend.name = "r"  # config /proj/c.toml
    backend.r.value_classes = "list"  # default
    backend.julia.value_classes = "namedtuple"  # default
    output.export_dir = "cli_export"  # command line
    output.runtime_dir = "runtime"  # default
    output.allow_partial = false  # default
    output.emit_gad = true  # command line
    output.emit_config = false  # default
    |}]
;;

let%expect_test "the command line wins over the config, for every kind of key" =
  show
    (resolve
       ~text:
         (backend
          ^ "[library]\n\
             name = \"a\"\n\
             [input]\n\
             header = \"x.h\"\n\
             include_roots = [\"r1\"]\n\
             [output]\n\
             emit_gad = false\n")
       ~set:
         [ "library.name=b"
         ; "input.header=y.h"
         ; "input.include_roots=r2"
         ; "output.emit_gad=true"
         ; "backend.name=julia"
         ]
       ());
  [%expect
    {|
    library.name = "b"  # command line
    input.header = "/work/y.h"  # command line
    input.flags = []  # default
    input.include_roots = ["/work/r2"]  # command line
    input.exclude_namespaces = ["detail", "internal"]  # default
    frontend.name = "cxx"  # default
    frontend.exe = "xport-frontend-cxx"  # default
    frontend.cxx.exception_names = "prefer-hardcoded"  # default
    frontend.cxx.profile = "modern"  # default
    backend.name = "julia"  # command line
    backend.r.value_classes = "list"  # default
    backend.julia.value_classes = "namedtuple"  # default
    output.export_dir = "export"  # default
    output.runtime_dir = "runtime"  # default
    output.allow_partial = false  # default
    output.emit_gad = true  # command line
    output.emit_config = false  # default
    |}]
;;

let%expect_test
    "paths: config-relative in the TOML, cwd-relative on the command line, programs only when they \
     have a slash"
  =
  let o =
    ok
      (resolve
         ~text:
           (backend
            ^ "[library]\n\
               name = \"t\"\n\
               [input]\n\
               compile_commands = \"build/cc.json\"\n\
               include_roots = [\"src\", \"/abs\"]\n\
               [frontend]\n\
               exe = \"bin/xport-frontend-cxx\"\n")
         ())
  in
  print_endline (Settings.string o "input.compile_commands");
  print_endline (String.concat " " (Settings.strings o "input.include_roots"));
  print_endline (Settings.string o "frontend.exe");
  let o =
    ok
      (Settings.resolve
         ~sections:Driver.sections
         ~cwd
         ~config:(Option.get (config toml_ok))
         ~set:[ "frontend.exe=xport-frontend-cxx" ]
         ())
  in
  print_endline (Settings.string o "frontend.exe");
  let o =
    ok
      (Settings.resolve
         ~sections:Driver.sections
         ~cwd
         ~config:(Option.get (config toml_ok))
         ~set:[ "frontend.exe=./b/x" ]
         ())
  in
  print_endline (Settings.string o "frontend.exe");
  [%expect
    {|
    /proj/build/cc.json
    /proj/src /abs
    /proj/bin/xport-frontend-cxx
    xport-frontend-cxx
    /work/./b/x
    |}]
;;

let%expect_test "list keys: = replaces, += appends, an empty value clears" =
  let flags set =
    String.concat
      " | "
      (Settings.strings
         (ok (resolve ~text:(toml_ok ^ "flags = [\"a\", \"b\"]\n") ~set ()))
         "input.flags")
  in
  print_endline (flags [ "input.flags=c" ]);
  print_endline (flags [ "input.flags+=c"; "input.flags+=d" ]);
  print_endline (flags [ "input.flags="; "input.flags+=e" ]);
  print_endline (flags [ "input.flags=c"; "input.flags=d" ]);
  [%expect
    {|
    c
    a | b | c | d
    e
    d
    |}]
;;

let%expect_test "every mistake names its source and the key" =
  List.iter
    (fun (text, set) -> show (resolve ~text ~set ()))
    [ toml_ok ^ "bogus = 1\n", []
    ; "[nope]\nx = 1\n", []
    ; toml_ok, [ "input.bogus=1" ]
    ; toml_ok, [ "library.name" ]
    ; toml_ok, [ "output.emit_gad=maybe" ]
    ; toml_ok, [ "backend.name=python" ]
    ; toml_ok, [ "library.name+=x" ]
    ; backend ^ "[library]\nname = 3\n[input]\nheader = \"a.h\"\n", []
    ; backend ^ "[library]\nname = \"1bad\"\n[input]\nheader = \"a.h\"\n", []
    ; backend ^ "[library]\nname = \"t\"\n[input]\n", []
    ; toml_ok, [ "input.compile_commands=c.json" ]
    ; backend ^ "[library]\nname = \"t\"\n[input]\ncompile_commands = \"c.json\"\n", []
    ; backend ^ "[input]\nheader = \"a.h\"\n", []
    ; "[library\n", []
    ; "[library]\nname = \"t\"\n[input]\nheader = \"a.h\"\n", []
    ];
  [%expect
    {|
    /proj/c.toml: unknown key "input.bogus" (expected one of: input.header, input.compile_commands, input.flags, input.include_roots, input.exclude_namespaces)
    /proj/c.toml: unknown key "nope.x" (expected a key of: backend, frontend, input, instantiate, library, output, rule)
    --set input.bogus=1: unknown key "input.bogus" (expected one of: input.header, input.compile_commands, input.flags, input.include_roots, input.exclude_namespaces)
    --set library.name: expected key=value or key+=value
    --set output.emit_gad=maybe: output.emit_gad: expected true or false, found "maybe"
    --set backend.name=python: backend.name: expected one of r, julia, dot, found "python"
    --set library.name+=x: library.name is not a list, so it cannot be appended to
    /proj/c.toml: library.name: expected string
    library.name: "1bad" must start with a letter and use only letters, digits, `_` and `.`
    one of input.header and input.compile_commands is required
    input.header and input.compile_commands cannot both be set
    input.include_roots is required with input.compile_commands
    library.name is required
    /proj/c.toml:2:0: Error in <string> at line 2 at column 0 (position 9)
    backend.name is required
    |}]
;;

let%expect_test "the typed Config the frontend reads" =
  let o = ok (resolve ~set:[ "input.flags+=-Ix" ] ()) in
  let s = Gad.Config.Graph.root (ok (Frontend_settings.to_config o)) in
  Printf.printf
    "%s %s [%s] [%s] [%s]\n"
    (Gad.Config.Settings.library s)
    (match Gad.Config.Settings.input s with
     | Header h -> h
     | CompileCommands c -> c)
    (String.concat " " (Gad.Config.Settings.flags s))
    (String.concat " " (Gad.Config.Settings.include_roots s))
    (String.concat " " (Gad.Config.Settings.exclude_namespaces s));
  [%expect {| toy /proj/inc/toy.h [-Ix] [/proj/inc] [detail internal] |}]
;;

let%expect_test
    "the exception-name mode is a key of [frontend.cxx] and reaches the frontend's Config"
  =
  let mode set =
    let o =
      ok
        (Settings.resolve
           ~sections:Driver.sections
           ~cwd
           ~config:
             { Settings.file = "/proj/c.toml"
             ; text =
                 backend
                 ^ "[library]\n\
                    name = \"toy\"\n\
                    [input]\n\
                    header = \"a.h\"\n\
                    [frontend.cxx]\n\
                    exception_names = \"prefer-rtti\"\n"
             }
           ~set
           ())
    in
    Gad.Config.Settings.exception_names (Gad.Config.Graph.root (ok (Frontend_settings.to_config o)))
  in
  let text : Gad.Config.exception_names -> string = function
    | Hardcoded -> "hardcoded"
    | PreferHardcoded -> "prefer-hardcoded"
    | PreferRtti -> "prefer-rtti"
    | Rtti -> "rtti"
  in
  print_endline (text (mode []));
  print_endline (text (mode [ "frontend.cxx.exception_names=hardcoded" ]));
  (match
     Settings.resolve
       ~sections:Driver.sections
       ~cwd
       ~config:(Option.get (config toml_ok))
       ~set:[ "frontend.cxx.exception_names=sometimes" ]
       ()
   with
   | Ok _ -> ()
   | Error e -> print_endline e);
  [%expect
    {|
    prefer-rtti
    hardcoded
    --set frontend.cxx.exception_names=sometimes: frontend.cxx.exception_names: expected one of hardcoded, prefer-hardcoded, prefer-rtti, rtti, found "sometimes"
    |}]
;;

(* Strings with quotes, backslashes, newlines and control characters survive the TOML we print. *)
let nasty =
  let%bind n = G.int_inclusive 0 12 in
  G.map
    ~f:(fun l -> String.of_seq (List.to_seq l))
    (G.list_with_length
       ~length:n
       (G.union [ G.char_alphanum; G.of_list [ '"'; '\\'; '\n'; '\t'; ' '; '\001'; '#'; '=' ] ]))
;;

let%test_unit "the printed settings resolve to the same values" =
  Qc.run
    (G.both nasty (G.list nasty))
    ~f:(fun (name_tail, flags) ->
      let o =
        ok
          (Settings.resolve
             ~sections:Driver.sections
             ~cwd
             ~config:(Option.get (config toml_ok))
             ~set:
               ([ "library.name=lib" ]
                @ List.map (fun f -> "input.flags+=" ^ f) flags
                @ [ "output.export_dir=" ^ name_tail ])
             ())
      in
      let again =
        ok
          (Settings.resolve
             ~sections:Driver.sections
             ~cwd
             ~config:{ Settings.file = "/x/again.toml"; text = Settings.to_toml o }
             ~set:[]
             ())
      in
      let same k = Settings.string_opt o k = Settings.string_opt again k in
      if
        not
          (same "library.name"
           && same "backend.name"
           && same "input.header"
           && same "output.export_dir"
           && Settings.strings o "input.flags" = Settings.strings again "input.flags")
      then failwith "round trip differs")
;;

let%expect_test "help lists every key with its type and default" =
  print_string (Settings.help ~sections:Driver.sections);
  [%expect
    {|
    rule                           array of tables        declaration directives (TOML array of tables)
    instantiate                    array of tables        class and function templates to instantiate (TOML array of tables)
    library.name                   string                 names the export shim files and the consumer library; a letter, then letters, digits, _ or .
    input.header                   path                   the provider's header (single-header mode); one of header / compile_commands
    input.compile_commands         path                   a compile_commands.json; one of header / compile_commands
    input.flags                    list of strings        extra compiler flags [default []]
    input.include_roots            list of paths          declarations are taken from files under these (default: the header's directory; required with compile_commands)
    input.exclude_namespaces       list of strings        namespaces whose declarations are left out [default ["detail", "internal"]]
    frontend.name                  cxx                    the provider-side frontend [default "cxx"]
    frontend.exe                   program                the frontend executable (a path, or a name looked up on PATH) [default "xport-frontend-cxx"]
    frontend.cxx.exception_names   hardcoded | prefer-hardcoded | prefer-rtti | rtti where the export shim takes a provider exception's type name from: hardcoded (the GAD's names, no RTTI code), prefer-hardcoded (RTTI only when just std::exception matched), prefer-rtti, rtti (an export shim compiled without RTTI is an error) [default "prefer-hardcoded"]
    frontend.cxx.identity_types    list of strings        qualified C++ records to expose as handles
    frontend.cxx.value_types       list of strings        qualified C++ aggregates to expose as values
    frontend.cxx.value_projections list of strings        value conversions of the form CLASS=EXTRACT[,RECONSTRUCT]
    frontend.cxx.pointer_facts     list of strings        pointer contract facts a signature leaves open: DECLARATION#PARAMETER[#PATH]=FACTS
    frontend.cxx.pointer_rules     list of strings        pointer rules of the form NAME: WHEN => FACTS
    frontend.cxx.ownership_facts   list of strings        ownership facts a result leaves open: DECLARATION#return=parent:self|static|unknown|param:NAME or ownership:owned
    frontend.cxx.ownership_rules   list of strings        ownership rules of the form NAME: WHEN => FACTS
    frontend.cxx.direction_facts   list of strings        direction facts a parameter leaves open: DECLARATION#PARAMETER=direction:in|out|inout
    frontend.cxx.direction_rules   list of strings        direction rules of the form NAME: WHEN => FACTS
    frontend.cxx.exception_facts   list of strings        exception facts for a function: DECLARATION#function=reporting:exceptions|status
    frontend.cxx.exception_rules   list of strings        exception rules of the form NAME: WHEN => FACTS
    frontend.cxx.consume_facts     list of strings        class argument facts: DECLARATION#PARAMETER=nullable:true|false (transfer and writable restate the type)
    frontend.cxx.consume_rules     list of strings        consume rules of the form NAME: WHEN => FACTS
    frontend.cxx.callback_facts    list of strings        callback contracts the provider's signature leaves open: DECLARATION#PARAMETER[#PATH]=invocation:calling_thread|any_thread
    frontend.cxx.profile           modern | none          the built-in contract rules of every client (a *_rules entry edits one by name: NAME: ... replaces it, -NAME deletes it): modern, none (no built-in rules) [default "modern"]
    backend.name                   r | julia | dot        the output backend (required)
    backend.r.value_classes        list | s3              R representation for value records [default "list"]
    backend.r.custom_print         list of strings        qualified value records whose S3 print method is supplied by the package
    backend.julia.value_classes    namedtuple | struct    Julia representation for value records [default "namedtuple"]
    output.export_dir              string                 archive directory for the export shim [default "export"]
    output.runtime_dir             string                 archive directory for the runtime library; export/ and import/ hold each side's runtime [default "runtime"]
    output.import_dir              string                 archive directory for the import shim and binding (default: the backend's own)
    output.allow_partial           true or false          warn about unsupported declarations and generate the remaining bindings [default false]
    output.emit_gad                true or false          also put gad.cbor and gad.sexp in the archive [default false]
    output.emit_config             true or false          also put the resolved settings in the archive as xport.toml [default false]
    |}]
;;

let%test_unit "resolved TOML preserves typed declaration rules" =
  let text =
    toml_ok
    ^ {|
[[rule]]
select = "toy::read"
set = { "nullable.item" = false, min = { size = 1 }, one_of = { kind = ["a,b", "c"] } }
|}
  in
  let options = ok (resolve ~text ()) in
  let reload = ok (resolve ~text:(Settings.to_toml options) ()) in
  let rules options = (ok (Frontend_settings.to_config options)).Gad.Config.Graph.rule in
  let original = Gad.Config.Rule.directives (rules options).(0) in
  let restored = Gad.Config.Rule.directives (rules reload).(0) in
  assert (original = restored);
  assert (List.length restored = 3)
;;

let%test_unit "a malformed constraint identifies its rule in TOML" =
  let text =
    toml_ok
    ^ {|
[[rule]]
select = "toy::read"
set = { length = [3, 2] }
|}
  in
  match resolve ~text () with
  | Error message -> assert (String.starts_with ~prefix:"/proj/c.toml: rule: rule #1:" message)
  | Ok _ -> failwith "accepted a reversed length interval"
;;
