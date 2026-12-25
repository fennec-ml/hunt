open Ppxlib
open Ast_builder.Default

let argument p =
  match p.pparam_desc with
  | Pparam_val (Nolabel, None, { ppat_desc = Ppat_constraint ({ ppat_desc = Ppat_var _ | Ppat_any; _ }, ty); _ }) -> Some ty
  | _ -> None

let explicit = "forall <generator> (fun x -> ...)"

(* A library without hunt.prop beside it hears "Unbound module Let_prop_needs_the_library_hunt_prop", which says what to do. *)
let run (case : Case.t) =
  let loc = case.loc and e = case.binding.pvb_expr in
  let name = estring ~loc case.name in
  match e.pexp_desc with
  | Pexp_function ((_ :: _ as params), _, _) ->
    let e = Condition.watch_function e in
    let types = List.filter_map argument params in
    if List.compare_lengths types params <> 0 then
      Location.raise_errorf ~loc "let%%prop: give every argument its type, as in fun (x : int) (s : string) -> ..., or write %s" explicit;
    (* several arguments are one tuple *)
    let whole = match types with [ t ] -> t | l -> ptyp_tuple ~loc l in
    let gen =
      try Generator.of_type ~at:loc whole
      with Generator.Unknown t ->
        Location.raise_errorf ~loc
          "let%%prop: no generator for %s. Known: unit, int, bool, char, string, bytes, float, int32, int64; list, array, option, result \
           and tuples of those; a type this file defines; and one with a generator of its own, M.gen for M.t or gen_t for t. Otherwise write %s"
          (Format.asprintf "%a" Pprintast.core_type t) explicit
    in
    let property =
      match types with
      | [ _ ] -> e
      | l ->
        let names = List.mapi (fun i _ -> Printf.sprintf "x%d" i) l in
        [%expr fun [%p ppat_tuple ~loc (List.map (pvar ~loc) names)] -> [%e eapply ~loc e (List.map (evar ~loc) names)]]
    in
    [%expr Let_prop_needs_the_library_hunt_prop.check ~name:[%e name] ~file:__FILE__ ~print:(Hunt_unit.Ppx.print [%e Declared.constant ~loc (Declared.shape ~at:loc whole)]) [%e gen] [%e property]]
  (* forall gen (fun x -> ...), with whatever is open or named *)
  | Pexp_apply (f, args) ->
    let is_forall = function { pexp_desc = Pexp_ident { txt; _ }; _ } -> Longident.last_exn txt = "forall" | _ -> false in
    let rec inner f = match f.pexp_desc with Pexp_open (_, f) -> inner f | Pexp_apply (f, _) -> inner f | _ -> is_forall f in
    let args = if inner f then List.map (fun (l, a) -> (l, if l = Nolabel then Condition.watch_function a else a)) args else args in
    [%expr Let_prop_needs_the_library_hunt_prop.check_named ~name:[%e name] ~file:__FILE__ [%e { e with pexp_desc = Pexp_apply (f, args) }]]
  | _ -> [%expr Let_prop_needs_the_library_hunt_prop.check_named ~name:[%e name] ~file:__FILE__ [%e e]]
