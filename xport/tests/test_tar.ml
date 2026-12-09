open Xport_driver
module G = Base_quickcheck.Generator
open G.Let_syntax

let ok = function
  | Ok v -> v
  | Error e -> failwith e
;;

let chars n g = G.map ~f:(fun l -> String.of_seq (List.to_seq l)) (G.list_with_length ~length:n g)
let component = chars 5 G.char_alphanum

let path_gen =
  let%bind n = G.int_inclusive 1 4 in
  let%map parts = G.list_with_length ~length:n component in
  String.concat "/" parts
;;

let entries_gen =
  let%map paths = G.list_with_length ~length:4 path_gen
  and contents = G.list_with_length ~length:4 (chars 20 G.char) in
  List.sort_uniq
    (fun (a : Tar.entry) b -> compare a.path b.path)
    (List.map2 (fun path contents -> { Tar.path; contents }) paths contents)
;;

let%test_unit "write then read gives the entries back, in path order" =
  Qc.run entries_gen ~f:(fun entries ->
    let back = ok (Tar.read (ok (Tar.write entries))) in
    if back <> List.sort (fun (a : Tar.entry) b -> compare a.path b.path) entries
    then failwith "round trip")
;;

let%test_unit "the archive does not depend on the order entries are given in" =
  Qc.run entries_gen ~f:(fun entries ->
    if ok (Tar.write entries) <> ok (Tar.write (List.rev entries)) then failwith "order matters")
;;

let%expect_test
    "an archive of one file is deterministic, block aligned and ends with two empty blocks"
  =
  let tar = ok (Tar.write [ { Tar.path = "a/b.txt"; contents = "hello" } ]) in
  Printf.printf
    "%d bytes, header name %S, mtime field %S, magic %S\n"
    (String.length tar)
    (String.sub tar 0 7)
    (String.sub tar 136 12)
    (String.sub tar 257 6);
  Printf.printf
    "padding then end: %b\n"
    (String.for_all (fun c -> c = '\000') (String.sub tar (512 + 5) (512 - 5 + 1024)));
  [%expect
    {|
    2048 bytes, header name "a/b.txt", mtime field "00000000000\000", magic "ustar\000"
    padding then end: true
    |}]
;;

let%test "a long path uses the ustar prefix field and reads back" =
  let dir = String.concat "/" (List.init 12 (fun _ -> "directory")) in
  let path = dir ^ "/file.txt" in
  String.length path > 100
  && ok (Tar.read (ok (Tar.write [ { Tar.path; contents = "x" } ])))
     = [ { Tar.path; contents = "x" } ]
;;

let%test "a path too long for ustar goes in a pax header and reads back" =
  let path =
    String.concat "/" (List.init 8 (fun i -> String.make 90 (Char.chr (97 + i)))) ^ "/f.txt"
  in
  let entries = [ { Tar.path; contents = "x" }; { Tar.path = "a"; contents = "y" } ] in
  String.length path > 300
  && ok (Tar.read (ok (Tar.write entries)))
     = List.sort (fun (a : Tar.entry) b -> compare a.path b.path) entries
;;

let%test "a pax record counts its own length digits" =
  List.for_all
    (fun n ->
       let r = Tar.pax_record "path" (String.make n 'p') in
       int_of_string (List.hd (String.split_on_char ' ' r)) = String.length r)
    [ 1; 3; 4; 5; 93; 94; 95; 96; 97; 98; 99; 100; 995; 996; 997 ]
;;

let%expect_test "bad paths and collisions are refused" =
  let show = function
    | Ok _ -> print_endline "ok"
    | Error e -> print_endline e
  in
  show (Tar.write [ { Tar.path = "/abs"; contents = "" } ]);
  show (Tar.write [ { Tar.path = "a/../b"; contents = "" } ]);
  show (Tar.write [ { Tar.path = "a"; contents = "1" }; { Tar.path = "a"; contents = "2" } ]);
  show
    (Tar.mux
       [ "shim", [ { Tar.path = "x"; contents = "" } ]
       ; "shim", [ { Tar.path = "x"; contents = "" } ]
       ]);
  [%expect
    {|
    /abs: absolute path
    a/../b: a path component is empty, `.` or `..`
    a: appears twice in the archive
    path collision: shim/x is produced twice
    |}]
;;
