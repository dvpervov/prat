let () =
  let path = Sys.argv.(1) in
  let src = In_channel.with_open_bin path In_channel.input_all in
  match Prat.Check.program (Prat.Ast.of_sexp (Prat.Sexp.parse_all src)) with
  | () -> print_endline "ok"
  | exception (Prat.Sexp.Error msg | Prat.Ast.Error msg | Prat.Check.Error msg) ->
      prerr_endline ("error: " ^ msg);
      exit 1
