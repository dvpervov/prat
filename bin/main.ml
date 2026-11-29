let () =
  try
    match List.tl (Array.to_list Sys.argv) with
    | [ "build" ] -> Prat.Build.project None
    | [ "build"; target ] -> Prat.Build.project (Some target)
    | [ file ] -> Prat.Build.single file
    | _ ->
        prerr_endline "usage: prat file.prat | prat build [target]";
        exit 1
  with
  | Prat.Sexp.Error msg
  | Prat.Ast.Error msg
  | Prat.Check.Error msg
  | Prat.Emit.Error msg
  | Prat.Resolve.Error msg
  | Prat.Project.Error msg
  | Prat.Build.Error msg
  ->
    prerr_endline ("error: " ^ msg);
    exit 1
