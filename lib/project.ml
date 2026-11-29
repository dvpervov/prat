exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let types =
  {|
(defstruct target (name str) (main str))
(defstruct dep (name str) (source str) (rev str) (hash str))
(defstruct project (targets (slice target)) (deps (slice dep)))
|}

type dep = { name : string; source : string; rev : string; hash : string }
type t = { targets : (string * string) list; deps : dep list }

let file = "project.prat"

let rec find_root dir =
  if Sys.file_exists (Filename.concat dir file) then Some dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then None else find_root parent

let with_defaults root (e : Ast.expr) : Ast.expr =
  let rec strip = function Ast.At (_, e) -> strip e | e -> e in
  let fields =
    match strip e with
    | Construct ("project", fields) -> fields
    | Call ("project", []) -> []
    | _ -> error "%s must contain a (project ...) value" file
  in
  let default f v fields = if List.mem_assoc f fields then fields else fields @ [ (f, v) ] in
  let target =
    Ast.Construct ("target", [ ("name", Str (Filename.basename root)); ("main", Str "main.prat") ])
  in
  Construct
    ( "project",
      fields
      |> default "targets" (Ast.SliceLit (TNamed ("target", []), [ target ]))
      |> default "deps" (Ast.SliceLit (TNamed ("dep", []), [])) )

let str (e : Tast.expr) =
  match e.desc with Str s -> s | _ -> error "%s: only literal values are allowed" file

let fields (e : Tast.expr) =
  match e.desc with Construct fields -> fields | _ -> error "%s: only literal values are allowed" file

let items (e : Tast.expr) =
  match e.desc with SliceLit es -> es | _ -> error "%s: only literal values are allowed" file

let unique what names =
  let rec go seen = function
    | [] -> ()
    | n :: rest ->
        if List.mem n seen then error "%s: duplicate %s %s" file what n;
        go (n :: seen) rest
  in
  go [] names

let load root =
  let path = Filename.concat root file in
  let src = In_channel.with_open_bin path In_channel.input_all in
  let value =
    try
      match Sexp.parse_all ~file src with
      | [ form ] ->
          let decls = Ast.of_sexp (Sexp.parse_all types) in
          Check.expr decls (with_defaults root (Ast.expr_of_sexp form)) (TNamed ("project", []))
      | _ -> error "%s must contain exactly one (project ...) value" file
    with Sexp.Error msg | Ast.Error msg | Check.Error msg ->
      if String.starts_with ~prefix:(file ^ ":") msg then error "%s" msg else error "%s: %s" file msg
  in
  let project = fields value in
  let targets =
    List.map
      (fun t ->
        let t = fields t in
        (str (List.assoc "name" t), str (List.assoc "main" t)))
      (items (List.assoc "targets" project))
  in
  let deps =
    List.map
      (fun d ->
        let d = fields d in
        let get f = str (List.assoc f d) in
        { name = get "name"; source = get "source"; rev = get "rev"; hash = get "hash" })
      (items (List.assoc "deps" project))
  in
  unique "target" (List.map fst targets);
  unique "dependency" (List.map (fun (d : dep) -> d.name) deps);
  { targets; deps }
