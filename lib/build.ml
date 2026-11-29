exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let read path = In_channel.with_open_bin path In_channel.input_all

let split_imports path (forms : Sexp.t list) =
  List.partition_map
    (function
      | Sexp.List [ Sym "import"; Str p ] -> Left p
      | List (Sym "import" :: _) as s -> error "%s: bad import: %s" path (Sexp.to_string s)
      | form -> Right form)
    forms

let prelude () = Ast.of_sexp (Sexp.parse_all Prelude.source)

let compile decls ~c_path ~exe =
  let decls, warnings = Check.program decls in
  List.iter (fun w -> prerr_endline ("warning: " ^ w)) warnings;
  let c = Emit.program decls in
  Out_channel.with_open_bin c_path (fun oc -> output_string oc c);
  let status = Sys.command (Filename.quote_command "cc" [ "-O2"; c_path; "-o"; exe; "-lgc"; "-lm" ]) in
  if status <> 0 then exit status

let single path =
  let imports, forms = split_imports path (Sexp.parse_all (read path)) in
  List.iter
    (fun i ->
      if String.starts_with ~prefix:"std/" i then error "no such package %s" i
      else error "%s imports %s: a single file may only import std; use prat build" path i)
    imports;
  let base = Filename.remove_extension path in
  compile (prelude () @ Ast.of_sexp forms) ~c_path:(base ^ ".c") ~exe:base

type file = { path : string; imports : string list; decls : Ast.decl list }
type package = { files : file list; names : string list }

let qualifier p = Filename.basename p

let validate_import (project : Project.t) entry importer p =
  let segments = String.split_on_char '/' p in
  if
    List.exists (fun s -> s = "" || s = "." || s = ".." || String.contains s '.') segments
    || String.starts_with ~prefix:"/" p
  then error "%s: bad import path %s" importer p;
  let first = List.hd segments in
  if first = "std" || List.exists (fun (d : Project.dep) -> d.name = first) project.deps then
    error "%s: no such package %s" importer p;
  if p = entry then error "%s: cannot import the main package %s" importer p

let load_package root project entry rel =
  let dir = if rel = "" then root else Filename.concat root rel in
  let names =
    if Sys.file_exists dir && Sys.is_directory dir then
      Sys.readdir dir |> Array.to_list
      |> List.filter (fun f ->
             Filename.check_suffix f ".prat" && f <> Project.file
             && not (Sys.is_directory (Filename.concat dir f)))
      |> List.sort compare
    else []
  in
  if names = [] then error "no such package %s" rel;
  let file name =
    let path = if rel = "" then name else Filename.concat rel name in
    try
      let imports, forms = split_imports path (Sexp.parse_all (read (Filename.concat root path))) in
      List.iter (validate_import project entry path) imports;
      let quals = List.map qualifier imports in
      List.iteri
        (fun i q ->
          if List.mem q (List.filteri (fun j _ -> j < i) quals) then
            error "%s: two imports named %s" path q)
        quals;
      { path; imports; decls = Ast.of_sexp forms }
    with Sexp.Error msg | Ast.Error msg -> error "%s: %s" path msg
  in
  let files = List.map file names in
  { files; names = List.concat_map (fun f -> List.map Check.decl_name f.decls) files }

let load_all root project entry =
  let loaded = Hashtbl.create 8 in
  let order = ref [] in
  let rec visit stack rel =
    if List.mem rel stack then (
      let rec from = function x :: rest when x <> rel -> from rest | path -> path in
      error "import cycle: %s" (String.concat " -> " (from (List.rev (rel :: stack)))));
    if not (Hashtbl.mem loaded rel) then (
      let pkg = load_package root project entry rel in
      Hashtbl.add loaded rel pkg;
      List.iter (fun f -> List.iter (visit (rel :: stack)) f.imports) pkg.files;
      order := rel :: !order)
  in
  visit [] entry;
  List.rev_map (fun rel -> (rel, Hashtbl.find loaded rel)) !order

let resolve entry packages =
  let prefix rel = if rel = entry then "" else rel ^ "/" in
  List.concat_map
    (fun (rel, pkg) ->
      List.concat_map
        (fun f ->
          let imports =
            List.map
              (fun p -> (qualifier p, (prefix p, (List.assoc p packages).names)))
              f.imports
          in
          let ctx = { Resolve.prefix = prefix rel; own = pkg.names; imports; params = [] } in
          try List.map (Resolve.decl ctx) f.decls
          with Resolve.Error msg -> error "%s: %s" f.path msg)
        pkg.files)
    packages

let target root project (name, main) =
  if not (Sys.file_exists (Filename.concat root main)) then error "target %s: no such file %s" name main;
  let entry = match Filename.dirname main with "." -> "" | d -> d in
  let packages = load_all root project entry in
  let build = Filename.concat root "build" in
  if not (Sys.file_exists build) then Sys.mkdir build 0o755;
  let exe = Filename.concat build name in
  compile (prelude () @ resolve entry packages) ~c_path:(exe ^ ".c") ~exe

let project selected =
  let root =
    match Project.find_root (Sys.getcwd ()) with
    | Some root -> root
    | None -> error "no %s found in this directory or any parent" Project.file
  in
  let project = Project.load root in
  List.iter
    (fun n ->
      if Sys.file_exists (Filename.concat root n) then
        error "a top-level directory cannot be named %s: it is reserved for an import" n)
    ("std" :: List.map (fun (d : Project.dep) -> d.name) project.deps);
  let targets =
    match selected with
    | None -> project.targets
    | Some n -> (
        match List.assoc_opt n project.targets with
        | Some main -> [ (n, main) ]
        | None -> error "no target %s" n)
  in
  List.iter (target root project) targets
