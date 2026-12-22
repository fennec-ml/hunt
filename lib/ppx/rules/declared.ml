open Ppxlib
module Show = Hunt_unit.Show

type 'a entry = { it : 'a; modules : string list; inside : location }
type declared = type_declaration entry

let types : type_declaration entry list ref = ref [] (* the last first *)
let values : (string * expression) entry list ref = ref []

let remember str =
  types := [];
  values := [];
  let rec items ~modules ~inside = List.iter (item ~modules ~inside)
  and item ~modules ~inside i =
    match i.pstr_desc with
    | Pstr_type (_, decls) -> List.iter (fun d -> types := { it = d; modules; inside } :: !types) decls
    | Pstr_value (_, bindings) -> List.iter (binding ~modules ~inside) bindings
    (* a fixture *)
    | Pstr_extension ((_, PStr str), _) -> items ~modules ~inside str
    | Pstr_module { pmb_name = { txt = Some name; _ }; pmb_expr; _ } -> modul ~modules:(modules @ [ name ]) pmb_expr
    | _ -> ()
  and binding ~modules ~inside vb =
    match vb.pvb_pat.ppat_desc with
    | Ppat_var { txt; _ } | Ppat_constraint ({ ppat_desc = Ppat_var { txt; _ }; _ }, _) -> values := { it = (txt, vb.pvb_expr); modules; inside } :: !values
    | _ -> ()
  and modul ~modules m =
    match m.pmod_desc with
    | Pmod_structure str -> items ~modules ~inside:m.pmod_loc str
    | Pmod_constraint (m, _) -> modul ~modules m
    | _ -> ()
  in
  let whole = match str, List.rev str with first :: _, last :: _ -> { first.pstr_loc with loc_end = last.pstr_loc.loc_end } | _ -> Location.none in
  items ~modules:[] ~inside:whole str

let contains outer (l : location) = outer.loc_start.pos_cnum <= l.loc_start.pos_cnum && l.loc_end.pos_cnum <= outer.loc_end.pos_cnum

let split = function Lident n -> Some ([], n) | Ldot _ as l -> ( match List.rev (Longident.flatten_exn l) with n :: path -> Some (List.rev path, n) | [] -> None) | Lapply _ -> None

(* named [path].n at [at]: in the module that path leads to, from any of the modules around *)
let means ~at path e = match path with [] -> contains e.inside at || e.modules = [] | _ -> e.modules = path

let find ~at name =
  Option.bind (split name) (fun (path, n) ->
      List.find_opt (fun e -> e.it.ptype_name.txt = n && means ~at path e) !types)

let before (a : location) (b : location) = a.loc_end.pos_cnum <= b.loc_start.pos_cnum

let definition ~at name =
  Option.bind (split name) (fun (path, n) -> List.find_opt (fun e -> fst e.it = n && before (snd e.it).pexp_loc at && means ~at path e) !values) |> Option.map (fun e -> snd e.it)

let defines ~at name = definition ~at name <> None

let beside ~from d name = match if contains d.inside from then [] else d.modules with [] -> Lident name | m :: rest -> Ldot (List.fold_left (fun l m -> Ldot (l, m)) (Lident m) rest, name)

(* ── how values are written ── *)

(* A declaration met again, in its own definition or a second time, is the same shape: [Same], filled in when it is known. *)
let shape_with known =
  let rec of_core ~at ~vars t : Show.shape =
    match t.ptyp_desc with
    | Ptyp_var v -> Option.value (List.assoc_opt v vars) ~default:Show.Any
    | Ptyp_alias (t, _) | Ptyp_poly (_, t) -> of_core ~at ~vars t
    | Ptyp_tuple parts -> Tuple (List.map (of_core ~at ~vars) parts)
    | Ptyp_variant (fields, _, _) ->
      Variants
        (List.filter_map
           (fun f ->
             match f.prf_desc with
             | Rtag (name, true, []) -> Some (name.txt, None)
             | Rtag (name, false, [ t ]) -> Some (name.txt, Some (of_core ~at ~vars t))
             | _ -> None)
           fields)
    | Ptyp_constr ({ txt; _ }, args) -> (
      let args = List.map (of_core ~at ~vars) args in
      match find ~at txt, txt, args with
      | Some d, _, _ -> declared ~at d args
      | None, Lident "bool", [] -> Bool
      | None, Lident "char", [] -> Char
      | None, Lident "unit", [] -> Unit
      | None, Lident "option", [ a ] -> Option a
      | None, Lident "result", [ a; b ] -> Result (a, b)
      | None, Lident ("list" | "array"), [ a ] -> List a
      | _ -> Any)
    | _ -> Any
  (* a [Record] right under a constructor is one written there: its fields are the constructor's *)
  and argument : Show.shape -> Show.shape = function Record _ as r -> Same (ref r) | s -> s
  and declared ~at { it = decl; _ } args =
    match List.find_opt (fun (d, a, _) -> d == decl && a = args) !known with
    | Some (_, _, same) -> Same same
    | None when List.length !known > 40 -> Any
    | None ->
      let same = ref Show.Any in
      known := (decl, args, same) :: !known;
      let vars = List.map2 (fun (p, _) a -> match p.ptyp_desc with Ptyp_var v -> (v, a) | _ -> ("", a)) decl.ptype_params args in
      (* what a definition names is what was visible there *)
      let at = if at.loc_start.pos_cnum < decl.ptype_loc.loc_start.pos_cnum then at else decl.ptype_loc in
      let labels l = List.map (fun l -> (l.pld_name.txt, of_core ~at ~vars l.pld_type)) l in
      let unboxed = List.exists (fun a -> a.attr_name.txt = "unboxed" || a.attr_name.txt = "ocaml.unboxed") decl.ptype_attributes in
      let shape : Show.shape =
        match decl.ptype_kind, decl.ptype_manifest with
        | _ when unboxed -> Any
        | Ptype_record l, _ -> Record (labels l)
        | Ptype_variant l, _ ->
          Sum
            (List.map
               (fun c ->
                 (c.pcd_name.txt, match c.pcd_args with Pcstr_tuple l -> List.map (fun t -> argument (of_core ~at ~vars t)) l | Pcstr_record l -> [ Show.Record (labels l) ]))
               l)
        | _, Some t -> of_core ~at ~vars t
        | _ -> Any
      in
      same := shape;
      shape
  in
  (of_core, declared)

let shape ~at t = (fst (shape_with (ref []))) ~at ~vars:[] t

let by_member ~at name members =
  Option.bind (split name) (fun (path, n) ->
      List.find_opt (fun e -> means ~at path e && List.mem n (members e.it)) !types)

let whole ~at = function
  | None -> Show.Any
  | Some e -> snd (shape_with (ref [])) ~at e (List.map (fun _ -> Show.Any) e.it.ptype_params)

let constructors d = match d.ptype_kind with Ptype_variant l -> List.map (fun c -> c.pcd_name.txt) l | _ -> []
let labels d = match d.ptype_kind with Ptype_record l -> List.map (fun l -> l.pld_name.txt) l | _ -> []
let shape_of_constructor ~at name = whole ~at (by_member ~at name constructors)
let shape_of_record ~at name = whole ~at (by_member ~at name labels)

let shape_of_field ~at name =
  match shape_of_record ~at name with Record fields -> List.assoc (Longident.last_exn name) fields | _ -> Any

let constant ~loc (shape : Show.shape) =
  let nothing = match shape with Any -> true | Tuple l -> List.for_all (( = ) Show.Any) l | _ -> false in
  Ast_builder.Default.estring ~loc (if nothing then "" else Marshal.to_string shape [])
