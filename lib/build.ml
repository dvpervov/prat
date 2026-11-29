exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let read path = In_channel.with_open_bin path In_channel.input_all

type import = { pkg : string; alias : string option; names : string list }

let split_exports path (forms : Sexp.t list) =
  List.partition_map
    (function
      | Sexp.List (_, Sym "export" :: items) as s ->
          let item = function
            | Sexp.Sym n -> (n, false)
            | List (_, [ Sym n; Sym ".." ]) -> (n, true)
            | _ -> error "%s: bad export: %s" path (Sexp.to_string s)
          in
          Left (List.map item items)
      | form -> Right form)
    forms
  |> fun (exports, forms) -> (List.concat exports, forms)

let split_imports path (forms : Sexp.t list) =
  List.partition_map
    (function
      | Sexp.List (_, Sym "import" :: Str pkg :: rest) as s ->
          let bad () = error "%s: bad import: %s" path (Sexp.to_string s) in
          let rec opts i = function
            | [] -> i
            | Sexp.Sym ":as" :: Sym a :: rest when i.alias = None && not (Ast.is_keyword a) ->
                opts { i with alias = Some a } rest
            | List (_, names) :: rest when i.names = [] && names <> [] ->
                opts
                  { i with names = List.map (function Sexp.Sym n -> n | _ -> bad ()) names }
                  rest
            | _ -> bad ()
          in
          Left (opts { pkg; alias = None; names = [] } rest)
      | List (_, Sym "import" :: _) as s -> error "%s: bad import: %s" path (Sexp.to_string s)
      | form -> Right form)
    forms

let prelude () = Ast.of_sexp (Sexp.parse_all ~file:"prelude" Prelude.source)

let located path msg = if String.starts_with ~prefix:(path ^ ":") msg then msg else path ^ ": " ^ msg

let write_if_changed path content =
  if Sys.file_exists path && read path = content then false
  else (
    Out_channel.with_open_bin path (fun oc -> output_string oc content);
    true)

exception Cc_failed of int

let cc args =
  let status = Sys.command (Filename.quote_command "cc" args) in
  if status <> 0 then raise (Cc_failed status)

let temp_dir () =
  let path = Filename.temp_file "prat-" "" in
  Sys.remove path;
  Sys.mkdir path 0o700;
  path

let remove_dir dir =
  Array.iter (fun f -> Sys.remove (Filename.concat dir f)) (Sys.readdir dir);
  Sys.rmdir dir

let runtime build =
  if not (Sys.file_exists build) then Sys.mkdir build 0o755;
  let src = Filename.concat build "prat_rt.c" and obj = Filename.concat build "prat_rt.o" in
  ignore (write_if_changed (Filename.concat build "prat_rt.h") Emit.runtime_h);
  if write_if_changed src Emit.runtime_c || not (Sys.file_exists obj) then cc [ "-O2"; "-c"; src; "-o"; obj ];
  obj

let compile ?(abstract = []) ?(hidden = []) decls ~build ~name ~exe =
  let decls, warnings = Check.program ~abstract ~hidden decls in
  List.iter (fun w -> prerr_endline ("warning: " ^ w)) warnings;
  let c = Emit.program decls in
  let obj = runtime build in
  let c_path = Filename.concat build (name ^ ".c") in
  Out_channel.with_open_bin c_path (fun oc -> output_string oc c);
  cc [ "-O2"; "-fno-builtin"; c_path; obj; "-o"; exe; "-lgc"; "-lm" ]


type file = { path : string; imports : import list; exports : (string * bool) list; decls : Ast.decl list }

type package = {
  files : file list;
  names : string list;
  exported : string list;
  abstract : string list;
  hidden : string list;
}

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
  if first = "std" then (if not (List.mem_assoc p Std.packages) then error "%s: no such package %s" importer p)
  else if List.exists (fun (d : Project.dep) -> d.name = first) project.deps then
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
      let imports, forms = split_imports path (Sexp.parse_all ~file:path (read (Filename.concat root path))) in
      let exports, forms = split_exports path forms in
      List.iter (fun i -> validate_import project entry path i.pkg) imports;
      check_distinct path "named" (List.map qualifier imports);
      check_distinct path "bring in" (List.concat_map (fun (i : import) -> i.names) imports);
      { path; imports; exports; decls = Ast.of_sexp forms }
    with Sexp.Error msg | Ast.Error msg -> raise (Error (located path msg))
  in
  let files = List.map file names in
  let decls = List.concat_map (fun f -> f.decls) files in
  let names = List.filter (( <> ) "") (List.map Check.decl_name decls) in
  let types = List.filter_map (function Ast.Struct { name; _ } | Enum { name; _ } -> Some name | _ -> None) decls in
  let exports = List.concat_map (fun f -> f.exports) files in
  if exports = [] then { files; names; exported = names; abstract = []; hidden = [] }
  else
    let pkg = if rel = "" then "the main package" else rel in
    List.iteri
      (fun i (n, _) ->
        if List.exists (fun (m, _) -> m = n) (List.filteri (fun j _ -> j < i) exports) then
          error "%s exports %s twice" pkg n)
      exports;
    List.iter
      (fun (n, transparent) ->
        if not (List.mem n names) then error "%s exports %s, which is not defined" pkg n;
        if transparent && not (List.mem n types) then error "%s: only types can be exported with (%s ..)" pkg n)
      exports;
    let exported = List.map fst exports in
    let rec visible = function
      | Ast.TNamed (n, args) ->
          if List.mem n types && not (List.mem n exported) then Some n else List.find_map visible args
      | TSlice t -> visible t
      | TMap (k, v) -> ( match visible k with Some n -> Some n | None -> visible v)
      | _ -> None
    in
    let check_types what ts =
      Option.iter (error "%s: exported %s mentions unexported type %s" pkg what) (List.find_map visible ts)
    in
    List.iter
      (function
        | Ast.Defn { name; params; ret; _ } | Extern { name; params; ret; _ } when List.mem name exported ->
            check_types name (ret :: List.map snd params)
        | Struct { name; fields; _ } when List.mem (name, true) exports -> check_types name (List.map snd fields)
        | Enum { name; params; variants; _ } when List.mem (name, true) exports ->
            check_types name
              (List.concat_map (fun (_, fs) -> List.map snd fs) variants
              |> List.filter (function Ast.TNamed (p, []) -> not (List.mem p params) | _ -> true))
        | _ -> ())
      decls;
    let prefix = if rel = entry then "" else rel ^ "/" in
    let abstract =
      List.filter_map (fun t -> if List.mem (t, true) exports then None else Some (prefix ^ t)) types
    in
    let hidden = List.filter_map (fun n -> if List.mem n exported then None else Some (prefix ^ n)) names in
    { files; names; exported; abstract; hidden }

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
      List.iter
        (fun f ->
          List.iter (fun i -> if not (List.mem_assoc i.pkg Std.packages) then visit (rel :: stack) i.pkg) f.imports)
        pkg.files;
      order := rel :: !order)
  in
  visit [] entry;
  List.rev_map (fun rel -> (rel, Hashtbl.find loaded rel)) !order

let resolve entry packages =
  let prefix rel = if rel = entry then "" else rel ^ "/" in
  let tables =
    List.map (fun (rel, p) -> (rel, (prefix rel, Resolve.names p.exported, Resolve.names p.names))) packages
  in
  let std = List.map (fun (pkg, names) -> (pkg, (pkg ^ "/", Resolve.names names, Resolve.names names))) Std.packages in
  let lookup pkg = match List.assoc_opt pkg std with Some t -> t | None -> List.assoc pkg tables in
  List.concat_map
    (fun (rel, pkg) ->
      let _, _, own = List.assoc rel tables in
      List.concat_map
        (fun f ->
          try
            let imports = List.map (fun i -> (qualifier i, lookup i.pkg)) f.imports in
            let selected = Hashtbl.create 16 in
            List.iter
              (fun (i : import) ->
                let pre, exported, names = lookup i.pkg in
                List.iter
                  (fun n ->
                    if not (Hashtbl.mem names n) then error "%s has no definition %s" (qualifier i) n;
                    if not (Hashtbl.mem exported n) then error "%s does not export %s" (qualifier i) n;
                    if Hashtbl.mem own n then
                      error "%s is imported from %s but also defined in this package" n (qualifier i);
                    Hashtbl.replace selected n pre)
                  i.names)
              f.imports;
            let ctx = { Resolve.prefix = prefix rel; own; imports; selected; params = [] } in
            List.map (Resolve.decl ctx) f.decls
          with Resolve.Error msg | Error msg -> raise (Error (located f.path msg)))
        pkg.files)
    packages

let single ?(keep = false) path =
  let imports, forms = split_imports path (Sexp.parse_all ~file:path (read path)) in
  let _, forms = split_exports path forms in
  List.iter
    (fun i ->
      if not (String.starts_with ~prefix:"std/" i.pkg) then
        error "%s imports %s: a single file may only import std; use prat build" path i.pkg;
      if not (List.mem_assoc i.pkg Std.packages) then error "no such package %s" i.pkg)
    imports;
  check_distinct path "named" (List.map qualifier imports);
  check_distinct path "bring in" (List.concat_map (fun (i : import) -> i.names) imports);
  let decls = Ast.of_sexp forms in
  let names = List.filter (( <> ) "") (List.map Check.decl_name decls) in
  let pkg =
    { files = [ { path; imports; exports = []; decls } ]; names; exported = names; abstract = []; hidden = [] }
  in
  let base = Filename.remove_extension path in
  let build = temp_dir () in
  Fun.protect
    ~finally:(fun () ->
      if keep then prerr_endline ("intermediate files kept in " ^ build) else remove_dir build)
    (fun () -> compile (prelude () @ resolve "" [ ("", pkg) ]) ~build ~name:(Filename.basename base) ~exe:base)

let target root project (name, main) =
  if not (Sys.file_exists (Filename.concat root main)) then error "target %s: no such file %s" name main;
  let entry = match Filename.dirname main with "." -> "" | d -> d in
  let packages = load_all root project entry in
  let build = Filename.concat root "build" in
  let exe = Filename.concat build name in
  let abstract = List.concat_map (fun (_, p) -> p.abstract) packages in
  let hidden = List.concat_map (fun (_, p) -> p.hidden) packages in
  compile ~abstract ~hidden (prelude () @ resolve entry packages) ~build ~name ~exe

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
