exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let read path = In_channel.with_open_bin path In_channel.input_all

type import = { pkg : string; alias : string option; names : string list }

let split_imports path (forms : Sexp.t list) =
  List.partition_map
    (function
      | Sexp.List (Sym "import" :: Str pkg :: rest) as s ->
          let bad () = error "%s: bad import: %s" path (Sexp.to_string s) in
          let rec opts i = function
            | [] -> i
            | Sexp.Sym ":as" :: Sym a :: rest when i.alias = None && not (Ast.is_keyword a) ->
                opts { i with alias = Some a } rest
            | List names :: rest when i.names = [] && names <> [] ->
                opts
                  { i with names = List.map (function Sexp.Sym n -> n | _ -> bad ()) names }
                  rest
            | _ -> bad ()
          in
          Left (opts { pkg; alias = None; names = [] } rest)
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
      if String.starts_with ~prefix:"std/" i.pkg then error "no such package %s" i.pkg
      else error "%s imports %s: a single file may only import std; use prat build" path i.pkg)
    imports;
  let base = Filename.remove_extension path in
  compile (prelude () @ Ast.of_sexp forms) ~c_path:(base ^ ".c") ~exe:base

type file = { path : string; imports : import list; decls : Ast.decl list }
type package = { files : file list; names : string list }

let qualifier i = match i.alias with Some a -> a | None -> Filename.basename i.pkg

let check_distinct path what names =
  List.iteri
    (fun i n ->
      if List.mem n (List.filteri (fun j _ -> j < i) names) then error "%s: two imports %s %s" path what n)
    names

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
      List.iter (fun i -> validate_import project entry path i.pkg) imports;
      check_distinct path "named" (List.map qualifier imports);
      check_distinct path "bring in" (List.concat_map (fun (i : import) -> i.names) imports);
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
      List.iter (fun f -> List.iter (fun i -> visit (rel :: stack) i.pkg) f.imports) pkg.files;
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
          try
            let imports =
              List.map (fun i -> (qualifier i, (prefix i.pkg, (List.assoc i.pkg packages).names))) f.imports
            in
            let selected =
              List.concat_map
                (fun (i : import) ->
                  let names = (List.assoc i.pkg packages).names in
                  List.map
                    (fun n ->
                      if not (List.mem n names) then error "%s has no definition %s" (qualifier i) n;
                      if List.mem n pkg.names then
                        error "%s is imported from %s but also defined in this package" n (qualifier i);
                      (n, prefix i.pkg))
                    i.names)
                f.imports
            in
            let ctx = { Resolve.prefix = prefix rel; own = pkg.names; imports; selected; params = [] } in
            List.map (Resolve.decl ctx) f.decls
          with Resolve.Error msg | Error msg -> error "%s: %s" f.path msg)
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
