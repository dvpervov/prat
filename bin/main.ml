let () =
  let path = Sys.argv.(1) in
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Prat.Sexp.parse_all src with
  | forms -> List.iter (fun f -> print_endline (Prat.Sexp.to_string f)) forms
  | exception Prat.Sexp.Error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
