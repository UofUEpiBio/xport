let () =
  print_string "let all = [\n";
  for i = 1 to Array.length Sys.argv - 1 do
    let path = Sys.argv.(i) in
    Printf.printf
      "(%S, {embedded_text|%s|embedded_text});\n"
      (Filename.basename path)
      (In_channel.with_open_bin path In_channel.input_all)
  done;
  print_string "]\n"
;;
