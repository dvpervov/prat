open Ast
open Tast

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let escape name =
  let b = Buffer.create (String.length name) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> Buffer.add_char b c
      | '_' -> Buffer.add_string b "__"
      | '-' -> Buffer.add_string b "_d"
      | c -> Printf.bprintf b "_x%02x" (Char.code c))
    name;
  Buffer.contents b

let is_c_ident s =
  s <> ""
  && (match s.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false)
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false)
       s

let rec mangle = function
  | TInt { signed; bits } -> (if signed then "i" else "u") ^ string_of_int bits
  | TFloat bits -> "f" ^ string_of_int bits
  | TBool -> "bool"
  | TUnit | TNever -> "unit"
  | TStr -> "str"
  | TSlice t -> "slice_" ^ mangle t
  | TBuf -> "buf"
  | TError -> "error"
  | TMap (k, v) -> "map_" ^ mangle k ^ "_" ^ mangle v
  | TVec t -> "vec_" ^ mangle t
  | TPtr t -> "ptr_" ^ mangle t
  | TNamed (n, args) -> "s_" ^ escape n ^ String.concat "" (List.map (fun a -> "_" ^ mangle a) args)

let c_ty = function
  | TInt { signed; bits } -> (if signed then "int" else "uint") ^ string_of_int bits ^ "_t"
  | TFloat 32 -> "float"
  | TFloat _ -> "double"
  | TBool -> "bool"
  | TUnit | TNever -> "prat_unit"
  | TStr -> "prat_str"
  | TSlice _ as t -> "prat_" ^ mangle t
  | TBuf -> "prat_buf"
  | TError -> "prat_error"
  | TMap _ -> "prat_map"
  | TVec _ -> "prat_vec"
  | TPtr _ -> "void *"
  | TNamed _ as t -> "prat_" ^ mangle t

let elem_ty = function TSlice t | TVec t -> t | _ -> assert false

let c_uwork = function TInt { bits = 64; _ } -> "uint64_t" | _ -> "uint32_t"
let c_var x = "v_" ^ escape x
let c_field f = "f_" ^ escape f

let c_int n ty =
  let lit = if n = Int64.min_int then "INT64_MIN" else Printf.sprintf "INT64_C(%Ld)" n in
  if ty = i64 then lit else Printf.sprintf "((%s)%s)" (c_ty ty) lit

let c_float f ty =
  let lit =
    if Float.is_nan f then "__builtin_nan(\"\")"
    else if f = Float.infinity then "__builtin_inf()"
    else if f = Float.neg_infinity then "(-__builtin_inf())"
    else
      let s = Printf.sprintf "%.17g" f in
      if String.contains s '.' || String.contains s 'e' then s else s ^ ".0"
  in
  Printf.sprintf "((%s)%s)" (c_ty ty) lit

let c_str s =
  let b = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | ' ' | '!' | '#' .. '>' | '@' | '[' | ']' .. '~') as c
        ->
          Buffer.add_char b c
      | c -> Printf.bprintf b "\\%03o" (Char.code c))
    s;
  Printf.sprintf "((prat_str){(const uint8_t *)\"%s\", %d})" (Buffer.contents b) (String.length s)

let wrapping = [ ("+", "+"); ("-", "-"); ("*", "*") ]

let plain =
  [ ("<", "<"); ("<=", "<="); (">", ">"); (">=", ">=");
    ("=", "=="); ("!=", "!="); ("and", "&&"); ("or", "||") ]

let ends_with_decl e =
  match e.desc with
  | Do es -> ( match List.rev es with { desc = VarDecl _; _ } :: _ -> true | _ -> false)
  | _ -> false

let temp_counter = ref 0
let void_externs : string list ref = ref []
let current_ret = ref TUnit
let error_ids : (string * int) list ref = ref []
let enums : (string * (string list * (string * (string * ty) list) list)) list ref = ref []
let structs : (string * (string * ty) list) list ref = ref []
let c_variant v = "u_" ^ escape v

let tag_of en v =
  let rec index i = function
    | [] -> assert false
    | (v', _) :: rest -> if v' = v then i else index (i + 1) rest
  in
  index 0 (snd (List.assoc en !enums))

let enum_name = function TNamed (en, _) -> en | _ -> assert false

let variants_of = function
  | TNamed (en, args) ->
      let params, variants = List.assoc en !enums in
      List.map (fun (v, fs) -> (v, List.map (fun (f, t) -> (f, Check.subst params args t)) fs)) variants
  | _ -> assert false

let simple e = match e.desc with Int _ | Float _ | Bool _ | Str _ | Var _ | Temp _ -> true | _ -> false
let alloc t = match t with TInt _ | TFloat _ | TBool | TUnit | TNever -> "prat_rt_alloc_atomic" | _ -> "prat_rt_alloc"

let literal e = match e.desc with Int _ | Float _ | Bool _ | Str _ | Temp _ -> true | _ -> false

let c_map_new kt vt =
  Printf.sprintf "prat_rt_map_new(%d, sizeof(%s), sizeof(%s))" (if kt = TStr then 1 else 0) (c_ty kt) (c_ty vt)

let needs_temps f args =
  not (List.mem f [ "and"; "or"; "std/map/get"; "std/map/put"; "std/map/del"; "std/str/sub"; "std/vec/push"; "std/vec/pop"; "std/vec/to-slice" ])
  && List.exists (fun a -> not (simple a)) args
  && List.length (List.filter (fun a -> not (literal a)) args) >= 2

let rec c_expr c_fn e =
  match e.desc with
  | Call (f, args) when needs_temps f args ->
      let decls = Buffer.create 64 in
      let arg a =
        if literal a then a
        else (
          incr temp_counter;
          let n = !temp_counter in
          Printf.bprintf decls "%s prat_t%d = %s; " (c_ty a.ty) n (c_expr c_fn a);
          { a with desc = Temp n })
      in
      let args = List.map arg args in
      Printf.sprintf "({ %s%s; })" (Buffer.contents decls) (c_expr c_fn { e with desc = Call (f, args) })
  | Temp n -> Printf.sprintf "prat_t%d" n
  | Null -> "((void *)0)"
  | Call ("data", [ x ]) -> (
      match x.ty with
      | TVec _ | TBuf -> Printf.sprintf "((void *)(%s)->ptr)" (c_expr c_fn x)
      | _ -> Printf.sprintf "((void *)(%s).ptr)" (c_expr c_fn x))
  | Call ("std/str/to-c", [ x ]) -> Printf.sprintf "((void *)prat_rt_cstr(%s))" (c_expr c_fn x)
  | Call ("std/str/from-c", [ x ]) -> Printf.sprintf "prat_rt_from_c(%s)" (c_expr c_fn x)
  | Construct fields ->
      let sets =
        List.map (fun (f, x) -> Printf.sprintf "prat_v.%s = %s; " (c_field f) (c_expr c_fn x)) fields
      in
      Printf.sprintf "({ %s prat_v; %sprat_v; })" (c_ty e.ty) (String.concat "" sets)
  | Field (x, f) -> Printf.sprintf "(%s).%s" (c_expr c_fn x) (c_field f)
  | SetField (x, path, v) ->
      Printf.sprintf "(%s.%s = %s, (prat_unit)0)" (c_var x)
        (String.concat "." (List.map c_field path)) (c_expr c_fn v)
  | Variant (v, fields) ->
      let sets =
        List.map
          (fun (f, x) ->
            Printf.sprintf "prat_v.u.%s.%s = %s; " (c_variant v) (c_field f) (c_expr c_fn x))
          fields
      in
      Printf.sprintf "({ %s prat_v; prat_v.tag = %d; %sprat_v; })" (c_ty e.ty)
        (tag_of (enum_name e.ty) v) (String.concat "" sets)
  | Try (x, convert) ->
      let fn_ret = !current_ret in
      let ok, bad, field =
        match x.ty with
        | TNamed ("result", _) -> ("ok", "err", Some "error")
        | _ -> ("some", "none", None)
      in
      let en = enum_name x.ty in
      let payload = Printf.sprintf "prat_x.u.%s.%s" (c_variant bad) (c_field "error") in
      let pass =
        match (field, convert, x.ty) with
        | Some f, Some fn, TNamed (_, [ _; (TNamed (n, []) as et) ]) ->
            Printf.sprintf
              "%s *prat_b = prat_rt_alloc(sizeof(%s)); *prat_b = %s; prat_ret.u.%s.%s = prat_rt_error_new(%s(*prat_b), NULL, %d, prat_b); "
              (c_ty et) (c_ty et) payload (c_variant bad) (c_field f) (c_fn fn) (List.assoc n !error_ids)
        | Some f, _, _ -> Printf.sprintf "prat_ret.u.%s.%s = %s; " (c_variant bad) (c_field f) payload
        | None, _, _ -> ""
      in
      Printf.sprintf
        "({ %s prat_x = %s; if (prat_x.tag == %d) { %s prat_ret; prat_ret.tag = %d; %sreturn prat_ret; } prat_x.u.%s.%s; })"
        (c_ty x.ty) (c_expr c_fn x) (tag_of en bad) (c_ty fn_ret) (tag_of en bad) pass (c_variant ok)
        (c_field "value")
  | Match (m, arms) ->
      let en = enum_name m.ty in
      let n = List.length arms in
      let arm i (v, binders, (body : Tast.expr)) =
        let cond =
          match v with
          | Some v when i < n - 1 -> Printf.sprintf "if (prat_m.tag == %d) " (tag_of en v)
          | _ -> ""
        in
        let binds =
          match v with
          | None -> ""
          | Some v ->
              let fields = List.assoc v (variants_of m.ty) in
              String.concat ""
                (List.map2
                   (fun x (f, t) ->
                     if x = "_" then ""
                     else
                       Printf.sprintf "%s %s = prat_m.u.%s.%s; " (c_ty t) (c_var x) (c_variant v)
                         (c_field f))
                   binders fields)
        in
        let run =
          if body.ty = TNever || e.ty = TNever then c_expr c_fn body
          else "prat_r = " ^ c_expr c_fn body
        in
        Printf.sprintf "%s{ %s%s; }" cond binds run
      in
      Printf.sprintf "({ %s prat_m = %s; %s prat_r; %s prat_r; })" (c_ty m.ty) (c_expr c_fn m)
        (c_ty e.ty) (String.concat " else " (List.mapi arm arms))
  | Int n -> c_int n e.ty
  | Float f -> c_float f e.ty
  | As x -> (
      match (x.ty, e.ty) with
      | TFloat _, TInt { signed; bits } ->
          let lo, hi =
            if signed then (Printf.sprintf "INT%d_MIN" bits, Printf.sprintf "INT%d_MAX" bits)
            else ("0", Printf.sprintf "UINT%d_MAX" bits)
          in
          Printf.sprintf
            "({ double prat_f = (double)%s; prat_f != prat_f ? (%s)0 : prat_f <= (double)%s ? (%s)%s : prat_f >= (double)%s ? (%s)%s : (%s)prat_f; })"
            (c_expr c_fn x) (c_ty e.ty) lo (c_ty e.ty) lo hi (c_ty e.ty) hi (c_ty e.ty)
      | _ -> Printf.sprintf "((%s)%s)" (c_ty e.ty) (c_expr c_fn x))
  | Bool b -> if b then "true" else "false"
  | Str s -> c_str s
  | Var x -> c_var x
  | If (c, a, b) when (a.ty = TNever) <> (b.ty = TNever) ->
      let branch x = if x.ty = TNever then c_expr c_fn x else "prat_tmp = " ^ c_expr c_fn x in
      Printf.sprintf "({ %s prat_tmp; if (%s) { %s; } else { %s; } prat_tmp; })" (c_ty e.ty)
        (c_expr c_fn c) (branch a) (branch b)
  | If (c, a, b) ->
      Printf.sprintf "(%s ? %s : %s)" (c_expr c_fn c) (c_expr c_fn a) (c_expr c_fn b)
  | While (c, body) ->
      Printf.sprintf "({ while (%s) { %s; } (prat_unit)0; })" (c_expr c_fn c) (c_expr c_fn body)
  | For (i, lo, hi, body) ->
      let t = c_ty lo.ty and v = c_var i in
      Printf.sprintf
        "({ %s prat_lo = %s; %s prat_hi = %s; for (%s %s = prat_lo; %s < prat_hi; %s++) { %s; } (prat_unit)0; })"
        t (c_expr c_fn lo) t (c_expr c_fn hi) t v v v (c_expr c_fn body)
  | ForMap (k, v, m, body) ->
      let kt, vt = match m.ty with TMap (kt, vt) -> (c_ty kt, c_ty vt) | _ -> assert false in
      Printf.sprintf
        "({ prat_map prat_mp = %s; for (int64_t prat_k = 0; prat_k < prat_mp->cap; prat_k++) { if (prat_mp->state[prat_k] != 1) continue; %s %s = ((%s *)prat_mp->keys)[prat_k]; %s %s = ((%s *)prat_mp->vals)[prat_k]; %s; } (prat_unit)0; })"
        (c_expr c_fn m) kt (c_var k) kt vt (c_var v) vt (c_expr c_fn body)
  | MapLit pairs ->
      let kt, vt = match e.ty with TMap (kt, vt) -> (kt, vt) | _ -> assert false in
      let puts =
        List.map
          (fun (k, v) ->
            Printf.sprintf "prat_k = %s; prat_val = %s; prat_rt_map_put(prat_mp, &prat_k, &prat_val); "
              (c_expr c_fn k) (c_expr c_fn v))
          pairs
      in
      Printf.sprintf "({ prat_map prat_mp = %s; %s prat_k; %s prat_val; %sprat_mp; })" (c_map_new kt vt)
        (c_ty kt) (c_ty vt) (String.concat "" puts)
  | Call (("std/str/parse-f64" | "std/str/parse-i64") as f, [ s ]) ->
      let ct, fn = if f = "std/str/parse-f64" then ("double", "prat_rt_parse_f64") else ("int64_t", "prat_rt_parse_i64") in
      Printf.sprintf
        "({ %s prat_n; %s prat_o; if (%s(%s, &prat_n)) { prat_o.tag = %d; prat_o.u.%s.%s = prat_n; } else { prat_o.tag = %d; } prat_o; })"
        ct (c_ty e.ty) fn (c_expr c_fn s) (tag_of "option" "some") (c_variant "some") (c_field "value")
        (tag_of "option" "none")
  | Call ("std/map/get", [ m; k ]) ->
      let vt = match m.ty with TMap (_, vt) -> vt | _ -> assert false in
      Printf.sprintf
        "({ prat_map prat_mp = %s; %s prat_k = %s; %s *prat_p = prat_rt_map_find(prat_mp, &prat_k); %s prat_o; if (prat_p) { prat_o.tag = %d; prat_o.u.%s.%s = *prat_p; } else { prat_o.tag = %d; } prat_o; })"
        (c_expr c_fn m) (c_ty k.ty) (c_expr c_fn k) (c_ty vt) (c_ty e.ty) (tag_of "option" "some")
        (c_variant "some") (c_field "value") (tag_of "option" "none")
  | Call ("std/map/put", [ m; k; v ]) ->
      Printf.sprintf
        "({ prat_map prat_mp = %s; %s prat_k = %s; %s prat_val = %s; prat_rt_map_put(prat_mp, &prat_k, &prat_val); (prat_unit)0; })"
        (c_expr c_fn m) (c_ty k.ty) (c_expr c_fn k) (c_ty v.ty) (c_expr c_fn v)
  | Call ("std/map/del", [ m; k ]) ->
      Printf.sprintf "({ prat_map prat_mp = %s; %s prat_k = %s; prat_rt_map_del(prat_mp, &prat_k); (prat_unit)0; })"
        (c_expr c_fn m) (c_ty k.ty) (c_expr c_fn k)
  | ForEach (x, xs, body) when (match xs.ty with TVec _ -> true | _ -> false) ->
      let et = c_ty (elem_ty xs.ty) in
      Printf.sprintf
        "({ prat_vec prat_s = %s; int64_t prat_n = prat_s->len; for (int64_t prat_k = 0; prat_k < prat_n; prat_k++) { %s %s = ((%s *)prat_s->ptr)[prat_k]; %s; } (prat_unit)0; })"
        (c_expr c_fn xs) et (c_var x) et (c_expr c_fn body)
  | VecLit es ->
      let et = c_ty (elem_ty e.ty) in
      let pushes =
        List.map (fun x -> Printf.sprintf "prat_e = %s; prat_rt_vec_push(prat_vv, &prat_e); " (c_expr c_fn x)) es
      in
      Printf.sprintf "({ prat_vec prat_vv = prat_rt_vec_new(sizeof(%s), %d); %s prat_e; %sprat_vv; })" et
        (if alloc (elem_ty e.ty) = "prat_rt_alloc_atomic" then 1 else 0) et
        (String.concat "" pushes)
  | Call ("std/vec/push", [ v; x ]) ->
      Printf.sprintf "({ prat_vec prat_vv = %s; %s prat_e = %s; prat_rt_vec_push(prat_vv, &prat_e); (prat_unit)0; })"
        (c_expr c_fn v) (c_ty x.ty) (c_expr c_fn x)
  | Call ("std/vec/pop", [ v ]) ->
      Printf.sprintf
        "({ prat_vec prat_vv = %s; %s prat_o; if (prat_vv->len > 0) { prat_vv->len--; prat_o.tag = %d; prat_o.u.%s.%s = ((%s *)prat_vv->ptr)[prat_vv->len]; } else { prat_o.tag = %d; } prat_o; })"
        (c_expr c_fn v) (c_ty e.ty) (tag_of "option" "some") (c_variant "some") (c_field "value")
        (c_ty (elem_ty v.ty)) (tag_of "option" "none")
  | Call ("std/vec/to-slice", [ v ]) ->
      let et = c_ty (elem_ty v.ty) in
      Printf.sprintf
        "({ prat_vec prat_vv = %s; %s *prat_p = %s((size_t)prat_vv->len * sizeof(%s) + 1); if (prat_vv->len > 0) __builtin_memcpy(prat_p, prat_vv->ptr, (size_t)prat_vv->len * sizeof(%s)); (%s){prat_p, prat_vv->len}; })"
        (c_expr c_fn v) et (alloc (elem_ty v.ty)) et et (c_ty e.ty)
  | Call ("at", [ xs; i ]) when (match xs.ty with TVec _ -> true | _ -> false) ->
      Printf.sprintf
        "({ prat_vec prat_vv = %s; int64_t prat_i = (int64_t)%s; if ((uint64_t)prat_i >= (uint64_t)prat_vv->len) prat_rt_oob(prat_i, prat_vv->len); ((%s *)prat_vv->ptr)[prat_i]; })"
        (c_expr c_fn xs) (c_expr c_fn i) (c_ty e.ty)
  | SetAt (xs, i, v) when (match xs.ty with TVec _ -> true | _ -> false) ->
      Printf.sprintf
        "({ prat_vec prat_vv = %s; int64_t prat_i = (int64_t)%s; if ((uint64_t)prat_i >= (uint64_t)prat_vv->len) prat_rt_oob(prat_i, prat_vv->len); ((%s *)prat_vv->ptr)[prat_i] = %s; (prat_unit)0; })"
        (c_expr c_fn xs) (c_expr c_fn i) (c_ty v.ty) (c_expr c_fn v)
  | ForEach (x, xs, body) when xs.ty = TStr ->
      Printf.sprintf
        "({ prat_str prat_s = %s; int64_t prat_k = 0; while (prat_k < prat_s.len) { int32_t %s = prat_rt_decode(prat_s, &prat_k); %s; } (prat_unit)0; })"
        (c_expr c_fn xs) (c_var x) (c_expr c_fn body)
  | Call ("std/str/sub", [ s; lo; hi ]) ->
      Printf.sprintf
        "({ prat_str prat_s = %s; int64_t prat_lo = %s; int64_t prat_hi = %s; if (prat_lo < 0 || prat_hi < prat_lo || prat_hi > prat_s.len) prat_rt_bad_sub(prat_lo, prat_hi, prat_s.len); (prat_str){prat_s.ptr + prat_lo, prat_hi - prat_lo}; })"
        (c_expr c_fn s) (c_expr c_fn lo) (c_expr c_fn hi)
  | Call ("std/str/append-rune", [ b; c ]) ->
      Printf.sprintf "prat_rt_buf_append_rune(%s, %s)" (c_expr c_fn b) (c_expr c_fn c)
  | ForEach (x, xs, body) ->
      Printf.sprintf
        "({ %s prat_s = %s; for (int64_t prat_k = 0; prat_k < prat_s.len; prat_k++) { %s %s = prat_s.ptr[prat_k]; %s; } (prat_unit)0; })"
        (c_ty xs.ty) (c_expr c_fn xs) (c_ty (elem_ty xs.ty)) (c_var x) (c_expr c_fn body)
  | Break -> "({ break; (prat_unit)0; })"
  | Continue -> "({ continue; (prat_unit)0; })"
  | Return x -> Printf.sprintf "({ return %s; (prat_unit)0; })" (c_expr c_fn x)
  | Let (bindings, body) ->
      let decl (x, e) = Printf.sprintf "%s %s = %s; " (c_ty e.ty) (c_var x) (c_expr c_fn e) in
      Printf.sprintf "({ %s%s; })" (String.concat "" (List.map decl bindings)) (c_expr c_fn body)
  | Do [] -> "((prat_unit)0)"
  | Do es ->
      let es = List.map (c_expr c_fn) es @ if ends_with_decl e then [ "((prat_unit)0)" ] else [] in
      Printf.sprintf "({ %s; })" (String.concat "; " es)
  | VarDecl (x, init) -> Printf.sprintf "%s %s = %s" (c_ty init.ty) (c_var x) (c_expr c_fn init)
  | Set (x, v) -> Printf.sprintf "(%s = %s, (prat_unit)0)" (c_var x) (c_expr c_fn v)
  | SetAt (xs, i, v) ->
      Printf.sprintf
        "({ %s prat_s = %s; int64_t prat_i = (int64_t)%s; if ((uint64_t)prat_i >= (uint64_t)prat_s.len) prat_rt_oob(prat_i, prat_s.len); prat_s.ptr[prat_i] = %s; (prat_unit)0; })"
        (c_ty xs.ty) (c_expr c_fn xs) (c_expr c_fn i) (c_expr c_fn v)
  | SliceLit [] -> Printf.sprintf "((%s){NULL, 0})" (c_ty e.ty)
  | SliceLit es ->
      let et = c_ty (elem_ty e.ty) in
      let init = List.mapi (fun i x -> Printf.sprintf "prat_p[%d] = %s; " i (c_expr c_fn x)) es in
      Printf.sprintf "({ %s *prat_p = %s(%d * sizeof(%s)); %s(%s){prat_p, %d}; })" et (alloc (elem_ty e.ty))
        (List.length es) et (String.concat "" init) (c_ty e.ty) (List.length es)
  | Make None -> (
      match e.ty with
      | TMap (kt, vt) -> c_map_new kt vt
      | TVec t -> Printf.sprintf "prat_rt_vec_new(sizeof(%s), %d)" (c_ty t) (if alloc t = "prat_rt_alloc_atomic" then 1 else 0)
      | _ -> "prat_rt_buf_new()")
  | Make (Some n) ->
      Printf.sprintf
        "({ int64_t prat_n = %s; if (prat_n < 0) prat_rt_bad_len(prat_n); size_t prat_sz = (size_t)prat_n * sizeof(%s); void *prat_m = %s(prat_sz + 1); __builtin_memset(prat_m, 0, prat_sz); (%s){prat_m, prat_n}; })"
        (c_expr c_fn n) (c_ty (elem_ty e.ty)) (alloc (elem_ty e.ty)) (c_ty e.ty)
  | Call ("at", [ xs; i ]) ->
      Printf.sprintf
        "({ %s prat_s = %s; int64_t prat_i = (int64_t)%s; if ((uint64_t)prat_i >= (uint64_t)prat_s.len) prat_rt_oob(prat_i, prat_s.len); prat_s.ptr[prat_i]; })"
        (c_ty xs.ty) (c_expr c_fn xs) (c_expr c_fn i)
  | Call ("str", [ a ]) -> (
      match a.ty with
      | TInt { signed = true; _ } -> Printf.sprintf "prat_rt_str_i64(%s)" (c_expr c_fn a)
      | TInt { signed = false; _ } -> Printf.sprintf "prat_rt_str_u64(%s)" (c_expr c_fn a)
      | TBool -> Printf.sprintf "(%s ? %s : %s)" (c_expr c_fn a) (c_str "true") (c_str "false")
      | TFloat 32 -> Printf.sprintf "prat_rt_str_f32(%s)" (c_expr c_fn a)
      | TFloat _ -> Printf.sprintf "prat_rt_str_f64(%s)" (c_expr c_fn a)
      | TBuf -> Printf.sprintf "prat_rt_buf_str(%s)" (c_expr c_fn a)
      | _ -> c_expr c_fn a)
  | Call ("std/str/concat", parts) ->
      let n = List.length parts in
      let sets = List.mapi (fun i x -> Printf.sprintf "prat_c[%d] = %s; " i (c_expr c_fn x)) parts in
      Printf.sprintf "({ prat_str prat_c[%d]; %sprat_rt_concat(%d, prat_c); })" (max n 1)
        (String.concat "" sets) n
  | Call ("error", [ s ]) -> Printf.sprintf "prat_rt_error_new(%s, NULL, 0, NULL)" (c_expr c_fn s)
  | Call ("error", [ s; c ]) ->
      Printf.sprintf "prat_rt_error_new(%s, %s, 0, NULL)" (c_expr c_fn s) (c_expr c_fn c)
  | Call ("std/error/msg", [ x ]) -> Printf.sprintf "(%s)->msg" (c_expr c_fn x)
  | Call ("std/error/cause", [ x ]) ->
      Printf.sprintf
        "({ prat_error prat_p = %s; %s prat_o; if (prat_p->cause) { prat_o.tag = %d; prat_o.u.%s.%s = prat_p->cause; } else { prat_o.tag = %d; } prat_o; })"
        (c_expr c_fn x) (c_ty e.ty) (tag_of "option" "some") (c_variant "some") (c_field "value")
        (tag_of "option" "none")
  | ErrorAs x ->
      let t = match e.ty with TNamed (_, [ (TNamed (n, []) as t) ]) -> (n, t) | _ -> assert false in
      Printf.sprintf
        "({ prat_error prat_p = %s; %s prat_o; prat_o.tag = %d; for (; prat_p; prat_p = prat_p->cause) if (prat_p->type_id == %d) { prat_o.tag = %d; prat_o.u.%s.%s = *(%s *)prat_p->payload; break; } prat_o; })"
        (c_expr c_fn x) (c_ty e.ty) (tag_of "option" "none") (List.assoc (fst t) !error_ids)
        (tag_of "option" "some") (c_variant "some") (c_field "value") (c_ty (snd t))
  | Call ("not", [ a ]) -> Printf.sprintf "(!%s)" (c_expr c_fn a)
  | Call ("std/io/print", [ a ]) -> Printf.sprintf "prat_rt_print(%s)" (c_expr c_fn a)
  | Call ("std/io/println", [ a ]) -> Printf.sprintf "prat_rt_println(%s)" (c_expr c_fn a)
  | Call ("len", [ a ]) when a.ty = TBuf || (match a.ty with TMap _ | TVec _ -> true | _ -> false) ->
      Printf.sprintf "(%s)->len" (c_expr c_fn a)
  | Call ("len", [ a ]) -> Printf.sprintf "(%s).len" (c_expr c_fn a)
  | Call ("std/str/append", [ b; s ]) ->
      Printf.sprintf "prat_rt_buf_append(%s, %s)" (c_expr c_fn b) (c_expr c_fn s)
  | Call ("=", [ a; b ]) when a.ty = TStr ->
      Printf.sprintf "prat_rt_str_eq(%s, %s)" (c_expr c_fn a) (c_expr c_fn b)
  | Call ("!=", [ a; b ]) when a.ty = TStr ->
      Printf.sprintf "(!prat_rt_str_eq(%s, %s))" (c_expr c_fn a) (c_expr c_fn b)
  | Call ((("/" | "%") as op), [ a; b ]) when not (Check.is_int a.ty) ->
      Printf.sprintf "(%s %s %s)" (c_expr c_fn a) op (c_expr c_fn b)
  | Call ((("/" | "%") as op), [ a; b ]) ->
      let t = c_ty a.ty and u = c_uwork a.ty in
      let signed = match a.ty with TInt { signed; _ } -> signed | _ -> false in
      let result =
        match (op, signed) with
        | "/", true -> Printf.sprintf "prat_b == -1 ? (%s)((%s)0 - (%s)prat_a) : (%s)(prat_a / prat_b)" t u u t
        | _, true -> Printf.sprintf "prat_b == -1 ? (%s)0 : (%s)(prat_a %% prat_b)" t t
        | _ -> Printf.sprintf "(%s)(prat_a %s prat_b)" t op
      in
      Printf.sprintf "({ %s prat_a = %s; %s prat_b = %s; if (prat_b == 0) prat_rt_div_zero(); %s; })" t
        (c_expr c_fn a) t (c_expr c_fn b) result
  | Call (op, [ a; b ]) when List.mem_assoc op wrapping && not (Check.is_int a.ty) ->
      Printf.sprintf "(%s %s %s)" (c_expr c_fn a) op (c_expr c_fn b)
  | Call (op, [ a; b ]) when List.mem_assoc op wrapping ->
      let u = c_uwork a.ty in
      Printf.sprintf "((%s)((%s)%s %s (%s)%s))" (c_ty a.ty) u (c_expr c_fn a)
        (List.assoc op wrapping) u (c_expr c_fn b)
  | Call (op, [ a; b ]) when List.mem_assoc op plain ->
      Printf.sprintf "(%s %s %s)" (c_expr c_fn a) (List.assoc op plain) (c_expr c_fn b)
  | Call (f, args) when List.mem f !void_externs ->
      Printf.sprintf "(%s(%s), (prat_unit)0)" (c_fn f) (String.concat ", " (List.map (c_expr c_fn) args))
  | Call (f, args) ->
      Printf.sprintf "%s(%s)" (c_fn f) (String.concat ", " (List.map (c_expr c_fn) args))

let runtime_h =
  {|#include <stdint.h>
#include <stdbool.h>
#include <stddef.h>

typedef uint8_t prat_unit;

typedef struct { const uint8_t *ptr; int64_t len; } prat_str;

prat_unit prat_rt_print(prat_str s);
prat_unit prat_rt_println(prat_str s);
bool prat_rt_str_eq(prat_str a, prat_str b);
prat_str prat_rt_str_bytes(const uint8_t *s, int64_t n);
prat_str prat_rt_str_i64(int64_t v);
prat_str prat_rt_str_u64(uint64_t v);
prat_str prat_rt_concat(int n, const prat_str *parts);
typedef struct { uint8_t *ptr; int64_t len; int64_t cap; } prat_buf_data;

typedef prat_buf_data *prat_buf;

prat_buf prat_rt_buf_new(void);
prat_unit prat_rt_buf_append(prat_buf b, prat_str s);
prat_str prat_rt_buf_str(prat_buf b);
prat_str prat_rt_str_float(double v, int max_prec, bool single);
prat_str prat_rt_str_f64(double v);
prat_str prat_rt_str_f32(float v);
typedef struct {
  uint8_t *keys;
  uint8_t *vals;
  uint8_t *state;
  int64_t cap, len, used;
  int32_t kind, ksize, vsize;
} prat_map_data;

typedef prat_map_data *prat_map;

uint64_t prat_rt_hash(prat_map m, const void *k);
bool prat_rt_key_eq(prat_map m, const void *a, const void *b);
prat_map prat_rt_map_new(int32_t kind, int32_t ksize, int32_t vsize);
int64_t prat_rt_map_slot(prat_map m, const void *k);
void *prat_rt_map_find(prat_map m, const void *k);
void prat_rt_map_insert(prat_map m, const void *k, const void *v);
void prat_rt_map_grow(prat_map m);
prat_unit prat_rt_map_put(prat_map m, const void *k, const void *v);
prat_unit prat_rt_map_del(prat_map m, const void *k);
int32_t prat_rt_decode(prat_str s, int64_t *k);
prat_unit prat_rt_buf_append_rune(prat_buf b, int32_t r);
void prat_rt_bad_sub(int64_t lo, int64_t hi, int64_t len);
char *prat_rt_cstr(prat_str s);
prat_str prat_rt_from_c(const void *p);
bool prat_rt_number_start(prat_str s);
bool prat_rt_parse_f64(prat_str s, double *out);
bool prat_rt_parse_i64(prat_str s, int64_t *out);
typedef struct prat_error_data *prat_error;

struct prat_error_data {
  prat_str msg;
  prat_error cause;
  int32_t type_id;
  void *payload;
};

prat_error prat_rt_error_new(prat_str msg, prat_error cause, int32_t id, void *payload);
typedef struct {
  uint8_t *ptr;
  int64_t len, cap;
  int32_t esize;
  int32_t atomic;
} prat_vec_data;

typedef prat_vec_data *prat_vec;

prat_vec prat_rt_vec_new(int32_t esize, int32_t atomic);
void prat_rt_vec_push(prat_vec v, const void *e);
void prat_rt_div_zero(void);
void prat_rt_oob(int64_t i, int64_t len);
void prat_rt_bad_len(int64_t n);
void prat_rt_init(void);
void *prat_rt_alloc(size_t n);
void *prat_rt_alloc_atomic(size_t n);
|}

let runtime_c =
  {|#include "prat_rt.h"
#include <stdio.h>
#include <string.h>
#include <stdlib.h>
#include <math.h>
#include <errno.h>
#include <gc.h>

prat_unit prat_rt_print(prat_str s) {
  fwrite(s.ptr, 1, (size_t)s.len, stdout);
  return 0;
}

prat_unit prat_rt_println(prat_str s) {
  prat_rt_print(s);
  fputc('\n', stdout);
  return 0;
}

bool prat_rt_str_eq(prat_str a, prat_str b) {
  return a.len == b.len && memcmp(a.ptr, b.ptr, (size_t)a.len) == 0;
}

prat_str prat_rt_str_bytes(const uint8_t *s, int64_t n) {
  uint8_t *p = GC_malloc_atomic(n > 0 ? (size_t)n : 1);
  if (n > 0) memcpy(p, s, (size_t)n);
  return (prat_str){p, n};
}

prat_str prat_rt_str_i64(int64_t v) {
  char tmp[24];
  return prat_rt_str_bytes((const uint8_t *)tmp, snprintf(tmp, sizeof tmp, "%lld", (long long)v));
}

prat_str prat_rt_str_u64(uint64_t v) {
  char tmp[24];
  return prat_rt_str_bytes((const uint8_t *)tmp, snprintf(tmp, sizeof tmp, "%llu", (unsigned long long)v));
}

prat_str prat_rt_concat(int n, const prat_str *parts) {
  int64_t len = 0;
  for (int i = 0; i < n; i++) len += parts[i].len;
  uint8_t *p = GC_malloc_atomic(len > 0 ? (size_t)len : 1);
  int64_t off = 0;
  for (int i = 0; i < n; i++) {
    memcpy(p + off, parts[i].ptr, (size_t)parts[i].len);
    off += parts[i].len;
  }
  return (prat_str){p, len};
}

prat_buf prat_rt_buf_new(void) {
  return GC_malloc(sizeof(prat_buf_data));
}

prat_unit prat_rt_buf_append(prat_buf b, prat_str s) {
  if (b->len + s.len > b->cap) {
    int64_t cap = b->cap > 0 ? b->cap * 2 : 16;
    while (cap < b->len + s.len) cap *= 2;
    uint8_t *p = GC_malloc_atomic((size_t)cap);
    if (b->len > 0) memcpy(p, b->ptr, (size_t)b->len);
    b->ptr = p;
    b->cap = cap;
  }
  if (s.len > 0) memcpy(b->ptr + b->len, s.ptr, (size_t)s.len);
  b->len += s.len;
  return 0;
}

prat_str prat_rt_buf_str(prat_buf b) {
  return prat_rt_str_bytes(b->ptr, b->len);
}

prat_str prat_rt_str_float(double v, int max_prec, bool single) {
  char tmp[400];
  int n = 0;
  if (v != v) n = snprintf(tmp, sizeof tmp, "nan");
  else if (isinf(v)) n = snprintf(tmp, sizeof tmp, v > 0 ? "inf" : "-inf");
  else {
    int prec = 1;
    for (; prec <= max_prec; prec++) {
      n = snprintf(tmp, sizeof tmp, "%.*e", prec - 1, v);
      if (single ? strtof(tmp, NULL) == (float)v : strtod(tmp, NULL) == v) break;
    }
    int exp = atoi(strchr(tmp, 'e') + 1);
    if (exp >= -5 && exp < 17) {
      int decimals = prec - 1 - exp;
      decimals = decimals < 0 ? 0 : decimals > 24 ? 24 : decimals;
      n = snprintf(tmp, sizeof tmp, "%.*f", decimals, v);
      if (!strchr(tmp, '.')) n += snprintf(tmp + n, sizeof tmp - n, ".0");
    }
  }
  return prat_rt_str_bytes((const uint8_t *)tmp, n);
}

prat_str prat_rt_str_f64(double v) { return prat_rt_str_float(v, 17, false); }

prat_str prat_rt_str_f32(float v) { return prat_rt_str_float(v, 9, true); }

uint64_t prat_rt_hash(prat_map m, const void *k) {
  const uint8_t *p = k;
  int64_t n = m->ksize;
  if (m->kind == 1) {
    prat_str s = *(const prat_str *)k;
    p = s.ptr;
    n = s.len;
  }
  uint64_t h = 1469598103934665603ULL;
  for (int64_t i = 0; i < n; i++) h = (h ^ p[i]) * 1099511628211ULL;
  return h;
}

bool prat_rt_key_eq(prat_map m, const void *a, const void *b) {
  if (m->kind == 1) return prat_rt_str_eq(*(const prat_str *)a, *(const prat_str *)b);
  return memcmp(a, b, (size_t)m->ksize) == 0;
}

prat_map prat_rt_map_new(int32_t kind, int32_t ksize, int32_t vsize) {
  prat_map m = GC_malloc(sizeof(prat_map_data));
  m->kind = kind;
  m->ksize = ksize;
  m->vsize = vsize;
  return m;
}

int64_t prat_rt_map_slot(prat_map m, const void *k) {
  if (m->cap == 0) return -1;
  uint64_t mask = (uint64_t)m->cap - 1;
  for (uint64_t i = prat_rt_hash(m, k) & mask;; i = (i + 1) & mask) {
    if (m->state[i] == 0) return -1;
    if (m->state[i] == 1 && prat_rt_key_eq(m, m->keys + i * m->ksize, k)) return (int64_t)i;
  }
}

void *prat_rt_map_find(prat_map m, const void *k) {
  int64_t i = prat_rt_map_slot(m, k);
  return i < 0 ? NULL : m->vals + i * m->vsize;
}

void prat_rt_map_insert(prat_map m, const void *k, const void *v) {
  uint64_t mask = (uint64_t)m->cap - 1;
  int64_t tomb = -1;
  uint64_t i = prat_rt_hash(m, k) & mask;
  for (;; i = (i + 1) & mask) {
    if (m->state[i] == 0) break;
    if (m->state[i] == 2) {
      if (tomb < 0) tomb = (int64_t)i;
    } else if (prat_rt_key_eq(m, m->keys + i * m->ksize, k)) {
      memcpy(m->vals + i * m->vsize, v, (size_t)m->vsize);
      return;
    }
  }
  if (tomb >= 0) i = (uint64_t)tomb;
  else m->used++;
  m->state[i] = 1;
  memcpy(m->keys + i * m->ksize, k, (size_t)m->ksize);
  memcpy(m->vals + i * m->vsize, v, (size_t)m->vsize);
  m->len++;
}

void prat_rt_map_grow(prat_map m) {
  prat_map_data old = *m;
  m->cap = old.cap == 0 ? 8 : (m->len + 1) * 4 <= old.cap ? old.cap : old.cap * 2;
  m->keys = GC_malloc((size_t)(m->cap * m->ksize));
  m->vals = GC_malloc((size_t)(m->cap * m->vsize));
  m->state = GC_malloc_atomic((size_t)m->cap);
  memset(m->state, 0, (size_t)m->cap);
  m->len = 0;
  m->used = 0;
  for (int64_t i = 0; i < old.cap; i++)
    if (old.state[i] == 1) prat_rt_map_insert(m, old.keys + i * m->ksize, old.vals + i * m->vsize);
}

prat_unit prat_rt_map_put(prat_map m, const void *k, const void *v) {
  if ((m->used + 1) * 2 > m->cap) prat_rt_map_grow(m);
  prat_rt_map_insert(m, k, v);
  return 0;
}

prat_unit prat_rt_map_del(prat_map m, const void *k) {
  int64_t i = prat_rt_map_slot(m, k);
  if (i >= 0) {
    m->state[i] = 2;
    m->len--;
  }
  return 0;
}

int32_t prat_rt_decode(prat_str s, int64_t *k) {
  const uint8_t *p = s.ptr + *k;
  int64_t left = s.len - *k;
  uint32_t c = p[0];
  int n = c < 0x80 ? 1 : (c & 0xE0) == 0xC0 ? 2 : (c & 0xF0) == 0xE0 ? 3 : (c & 0xF8) == 0xF0 ? 4 : 0;
  if (n == 1) {
    *k += 1;
    return (int32_t)c;
  }
  if (n == 0 || n > left) {
    *k += 1;
    return 0xFFFD;
  }
  c &= 0x7F >> n;
  for (int i = 1; i < n; i++) {
    if ((p[i] & 0xC0) != 0x80) {
      *k += 1;
      return 0xFFFD;
    }
    c = (c << 6) | (p[i] & 0x3F);
  }
  static const uint32_t min[] = {0, 0, 0x80, 0x800, 0x10000};
  if (c < min[n] || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF)) {
    *k += 1;
    return 0xFFFD;
  }
  *k += n;
  return (int32_t)c;
}

prat_unit prat_rt_buf_append_rune(prat_buf b, int32_t r) {
  uint32_t c = (uint32_t)r;
  if (r < 0 || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF)) c = 0xFFFD;
  uint8_t tmp[4];
  int n;
  if (c < 0x80) {
    tmp[0] = (uint8_t)c;
    n = 1;
  } else if (c < 0x800) {
    tmp[0] = (uint8_t)(0xC0 | (c >> 6));
    tmp[1] = (uint8_t)(0x80 | (c & 0x3F));
    n = 2;
  } else if (c < 0x10000) {
    tmp[0] = (uint8_t)(0xE0 | (c >> 12));
    tmp[1] = (uint8_t)(0x80 | ((c >> 6) & 0x3F));
    tmp[2] = (uint8_t)(0x80 | (c & 0x3F));
    n = 3;
  } else {
    tmp[0] = (uint8_t)(0xF0 | (c >> 18));
    tmp[1] = (uint8_t)(0x80 | ((c >> 12) & 0x3F));
    tmp[2] = (uint8_t)(0x80 | ((c >> 6) & 0x3F));
    tmp[3] = (uint8_t)(0x80 | (c & 0x3F));
    n = 4;
  }
  return prat_rt_buf_append(b, (prat_str){tmp, n});
}

void prat_rt_bad_sub(int64_t lo, int64_t hi, int64_t len) {
  fflush(stdout);
  fprintf(stderr, "substring [%lld, %lld) out of range for length %lld\n", (long long)lo, (long long)hi, (long long)len);
  exit(2);
}

char *prat_rt_cstr(prat_str s) {
  char *b = GC_malloc_atomic((size_t)s.len + 1);
  if (s.len > 0) memcpy(b, s.ptr, (size_t)s.len);
  b[s.len] = 0;
  return b;
}

bool prat_rt_number_start(prat_str s) {
  return s.len > 0 && !strchr(" \t\n\r\v\f", s.ptr[0]);
}

bool prat_rt_parse_f64(prat_str s, double *out) {
  if (!prat_rt_number_start(s)) return false;
  char *b = prat_rt_cstr(s), *end;
  double v = strtod(b, &end);
  if (end != b + s.len) return false;
  *out = v;
  return true;
}

bool prat_rt_parse_i64(prat_str s, int64_t *out) {
  if (!prat_rt_number_start(s)) return false;
  char *b = prat_rt_cstr(s), *end;
  errno = 0;
  long long v = strtoll(b, &end, 10);
  if (end != b + s.len || errno == ERANGE) return false;
  *out = (int64_t)v;
  return true;
}

prat_error prat_rt_error_new(prat_str msg, prat_error cause, int32_t id, void *payload) {
  prat_error e = GC_malloc(sizeof(struct prat_error_data));
  if (cause) {
    prat_str parts[3] = {msg, {(const uint8_t *)": ", 2}, cause->msg};
    msg = prat_rt_concat(3, parts);
  }
  e->msg = msg;
  e->cause = cause;
  e->type_id = id;
  e->payload = payload;
  return e;
}

prat_vec prat_rt_vec_new(int32_t esize, int32_t atomic) {
  prat_vec v = GC_malloc(sizeof(prat_vec_data));
  v->esize = esize;
  v->atomic = atomic;
  return v;
}

void prat_rt_vec_push(prat_vec v, const void *e) {
  if (v->len == v->cap) {
    int64_t cap = v->cap > 0 ? v->cap * 2 : 8;
    uint8_t *p = v->atomic ? GC_malloc_atomic((size_t)(cap * v->esize)) : GC_malloc((size_t)(cap * v->esize));
    if (v->len > 0) memcpy(p, v->ptr, (size_t)(v->len * v->esize));
    v->ptr = p;
    v->cap = cap;
  }
  memcpy(v->ptr + v->len * v->esize, e, (size_t)v->esize);
  v->len++;
}

void prat_rt_div_zero(void) {
  fflush(stdout);
  fprintf(stderr, "division by zero\n");
  exit(2);
}

void prat_rt_oob(int64_t i, int64_t len) {
  fflush(stdout);
  fprintf(stderr, "index %lld out of range for length %lld\n", (long long)i, (long long)len);
  exit(2);
}

prat_str prat_rt_from_c(const void *p) {
  if (!p) {
    fflush(stdout);
    fprintf(stderr, "null pointer passed to str/from-c\n");
    exit(2);
  }
  return prat_rt_str_bytes(p, (int64_t)strlen(p));
}

void prat_rt_bad_len(int64_t n) {
  fflush(stdout);
  fprintf(stderr, "negative slice length %lld\n", (long long)n);
  exit(2);
}

void prat_rt_init(void) { GC_INIT(); }

void *prat_rt_alloc(size_t n) { return GC_malloc(n); }

void *prat_rt_alloc_atomic(size_t n) { return GC_malloc_atomic(n); }
|}

let rec types_in acc t =
  if List.mem t acc then acc
  else
    match t with
    | TSlice e -> types_in (t :: acc) e
    | TNamed (_, args) -> List.fold_left types_in (t :: acc) args
    | TMap (k, v) -> types_in (types_in (t :: acc) k) v
    | TVec e -> types_in (t :: acc) e
    | _ -> t :: acc

let rec expr_types acc e = List.fold_left expr_types (types_in acc e.ty) (children e)

let decl_types acc = function
  | Defn { params; ret; body; _ } ->
      expr_types (List.fold_left types_in acc (ret :: List.map snd params)) body
  | Extern { params; ret; _ } -> List.fold_left types_in acc (ret :: List.map snd params)
  | Struct { name; _ } | Enum { name; params = []; _ } -> types_in acc (TNamed (name, []))
  | Deferror _ -> acc
  | Enum _ -> acc

let def_of = function
  | TNamed (n, []) when List.mem_assoc n !structs -> `Struct (List.assoc n !structs)
  | t -> `Enum (variants_of t)

let fields_of = function `Struct fs -> fs | `Enum vs -> List.concat_map snd vs

let rec close acc = function
  | [] -> acc
  | t :: rest when List.mem t acc -> close acc rest
  | t :: rest ->
      let more =
        match t with
        | TNamed _ -> List.concat_map (fun (_, ft) -> types_in [] ft) (fields_of (def_of t))
        | TSlice e -> types_in [] e
        | TMap (k, v) -> types_in (types_in [] k) v
        | TVec e -> types_in [] e
        | _ -> []
      in
      close (t :: acc) (more @ rest)

let ordered_named types =
  let named = List.filter (function TNamed _ -> true | _ -> false) types in
  let rec visit done_ t =
    if List.mem t done_ then done_
    else
      let deps =
        List.filter_map (function _, (TNamed _ as d) -> Some d | _ -> None) (fields_of (def_of t))
      in
      t :: List.fold_left visit done_ deps
  in
  List.rev (List.fold_left visit [] named)

let c_fields fields =
  String.concat "" (List.map (fun (f, t) -> Printf.sprintf " %s %s;" (c_ty t) (c_field f)) fields)

let c_def_body = function
  | `Struct fields -> c_fields fields
  | `Enum variants ->
      let members =
        List.filter_map
          (fun (v, fs) ->
            if fs = [] then None else Some (Printf.sprintf " struct {%s } %s;" (c_fields fs) (c_variant v)))
          variants
      in
      " int32_t tag;" ^ if members = [] then "" else " union {" ^ String.concat "" members ^ " } u;"

let rec depth = function TSlice t -> 1 + depth t | _ -> 0

let c_params = function
  | [] -> "void"
  | ps -> String.concat ", " (List.map (fun (x, t) -> c_ty t ^ " " ^ c_var x) ps)

let program decls =
  let externs =
    List.filter_map (function Extern { name; _ } -> Some name | Defn _ | Struct _ | Enum _ | Deferror _ -> None) decls
  in
  let c_name n = match String.rindex_opt n '/' with Some i -> String.sub n (i + 1) (String.length n - i - 1) | None -> n in
  List.iter (fun n -> if not (is_c_ident (c_name n)) then error "extern %s is not a valid C name" n) externs;
  let c_fn f = if List.mem f externs then c_name f else "prat_" ^ escape f in
  void_externs := List.filter_map (function Extern { name; ret = TUnit; _ } -> Some name | _ -> None) decls;
  let header = function
    | Extern { name; params; ret = TUnit; _ } -> Some (Printf.sprintf "void %s(%s)" (c_fn name) (c_params params))
    | Defn { name; params; ret; _ } | Extern { name; params; ret; _ } ->
        Some (Printf.sprintf "%s %s(%s)" (c_ty ret) (c_fn name) (c_params params))
    | Struct _ | Enum _ | Deferror _ -> None
  in
  let has_main =
    List.exists
      (function Defn { name = "main"; params = []; ret; _ } -> ret = i64 | _ -> false)
      decls
  in
  if not has_main then error "missing (defn main () i64 ...)";
  let b = Buffer.create 1024 in
  Buffer.add_string b "#include \"prat_rt.h\"\n\n";
  error_ids :=
    List.mapi (fun i (n, _) -> (n, i + 1))
      (List.filter_map (function Deferror { ty; fn } -> Some (ty, fn) | _ -> None) decls);
  enums :=
    List.filter_map (function Enum { name; params; variants } -> Some (name, (params, variants)) | _ -> None) decls;
  structs := List.filter_map (function Struct { name; fields } -> Some (name, fields) | _ -> None) decls;
  let types = close [] (List.fold_left decl_types [] decls) in
  let named = ordered_named types in
  List.iter (fun t -> let c = c_ty t in Printf.bprintf b "typedef struct %s %s;\n" c c) named;
  List.filter (function TSlice _ -> true | _ -> false) types
  |> List.sort (fun a b -> compare (depth a) (depth b))
  |> List.iter (fun t ->
         Printf.bprintf b "typedef struct { %s *ptr; int64_t len; } %s;\n" (c_ty (elem_ty t)) (c_ty t));
  List.iter (fun t -> Printf.bprintf b "struct %s {%s };\n" (c_ty t) (c_def_body (def_of t))) named;
  Buffer.add_string b "\n";
  List.iter (fun d -> Option.iter (Printf.bprintf b "%s;\n") (header d)) decls;
  List.iter
    (function
      | Defn { body; ret; _ } as d ->
          current_ret := ret;
          Printf.bprintf b "\n%s {\n  return %s;\n}\n" (Option.get (header d)) (c_expr c_fn body)
      | Extern _ | Struct _ | Enum _ | Deferror _ -> ())
    decls;
  Buffer.add_string b "\nint main(void) {\n  prat_rt_init();\n  return (int)prat_main();\n}\n";
  Buffer.contents b
