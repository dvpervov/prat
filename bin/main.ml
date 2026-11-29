let () =
  let path = Sys.argv.(1) in
  let src = In_channel.with_open_bin path In_channel.input_all in
  let c =
    try
      let prelude = Prat.Sexp.parse_all Prat.Prelude.source |> Prat.Ast.of_sexp in
      let user = Prat.Sexp.parse_all src |> Prat.Ast.of_sexp in
      let decls, warnings = Prat.Check.program (prelude @ user) in
      List.iter (fun w -> prerr_endline ("warning: " ^ w)) warnings;
      Prat.Emit.program decls
    with Prat.Sexp.Error msg | Prat.Ast.Error msg | Prat.Check.Error msg | Prat.Emit.Error msg ->
      prerr_endline ("error: " ^ msg);
      exit 1
  in
  let base = Filename.remove_extension path in
  let c_path = base ^ ".c" in
  Out_channel.with_open_bin c_path (fun oc -> output_string oc c);
  exit (Sys.command (Filename.quote_command "cc" [ "-O2"; c_path; "-o"; base; "-lgc"; "-lm" ]))
