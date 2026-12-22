open Ppxlib
open Ast_builder.Default

exception Unknown of core_type

let gen ~loc name = evar ~loc ("Hunt_prop.Gen." ^ name)
let base = [ "unit"; "int"; "bool"; "char"; "string"; "bytes"; "float"; "int32"; "int64" ]

(* a definition in use, with its arguments; its generator is a function of how much deeper a value may get *)
type instance = { d : Declared.declared; args : core_type list; name : string; vars : (string * core_type) list }

let substitute vars =
  let map = object
    inherit Ast_traverse.map as super
    method! core_type t = match t.ptyp_desc with Ptyp_var v -> Option.value (List.assoc_opt v vars) ~default:t | _ -> super#core_type t
  end in
  map#core_type

let same_type a b = Format.asprintf "%a" Pprintast.core_type a = Format.asprintf "%a" Pprintast.core_type b

(* the parts of a definition: constructors with their arguments; a record has one, without a name *)
let alternatives i : (constructor_declaration option * core_type list) list =
  let own = substitute i.vars in
  let labels l = List.map (fun l -> own l.pld_type) l in
  match i.d.it.ptype_kind with
  | Ptype_record l -> [ (None, labels l) ]
  | Ptype_variant l ->
    List.map
      (fun c ->
        if c.pcd_res <> None then raise_notrace Exit;
        (Some c, match c.pcd_args with Pcstr_tuple l -> List.map own l | Pcstr_record l -> labels l))
      l
  | _ -> raise_notrace Exit

let of_type ~at whole =
  let loc = { at with loc_ghost = true } in
  let instances = ref [] in
  let resolve ~at t =
    match t.ptyp_desc with
    | Ptyp_constr ({ txt; _ }, args) -> (
      match Declared.find ~at txt with
      | Some d when d.it.ptype_private = Public ->
        let own = match d.it.ptype_name.txt with "t" -> [ "gen"; "gen_t" ] | n -> [ "gen_" ^ n ] in
        let own = List.map (Declared.beside ~from:loc d) own in
        (match List.find_opt (Declared.defines ~at:loc) own with
         | Some gen -> `Own gen
         | None -> (
           match d.it.ptype_kind, d.it.ptype_manifest with
           | (Ptype_record _ | Ptype_variant _), _ -> `Definition (d, args)
           | _, Some t -> `Same_as (d, args, t)
           | _ -> raise (Unknown t)))
      | _ -> `Elsewhere (txt, args))
    | _ -> `No_name
  in
  let vars (d : Declared.declared) args =
    try List.map2 (fun (p, _) a -> match p.ptyp_desc with Ptyp_var v -> (v, a) | _ -> ("", a)) d.it.ptype_params args with Invalid_argument _ -> []
  in
  let instance d args =
    match List.find_opt (fun i -> i.d.Declared.it == d.Declared.it && List.equal same_type i.args args) !instances with
    | Some i -> (i, false)
    | None ->
      if List.length !instances > 60 then raise (Unknown whole);
      let i = { d; args; name = Printf.sprintf "__gen_%s_%d" d.it.ptype_name.txt (List.length !instances); vars = vars d args } in
      instances := !instances @ [ i ];
      (i, true)
  in
  (* the definitions a value of this type needs, and those that a list or an option of it could do without *)
  let rec needs ~at ~strict t =
    match t.ptyp_desc with
    | Ptyp_tuple l -> List.concat_map (needs ~at ~strict) l
    | Ptyp_variant _ -> []
    | _ -> (
      match resolve ~at t with
      | `Definition (d, args) -> [ fst (instance d args) ]
      | `Same_as (d, args, t) -> needs ~at:d.it.ptype_loc ~strict (substitute (vars d args) t)
      | `Elsewhere (Lident ("list" | "option" | "array"), l) -> if strict then [] else List.concat_map (needs ~at ~strict) l
      | `Elsewhere (Lident "result", l) -> List.concat_map (needs ~at ~strict) l
      | _ -> [])
  in
  let place i = i.d.it.ptype_loc in
  let rec all_from seen = function
    | [] -> seen
    | i :: rest when List.memq i seen -> all_from seen rest
    | i :: rest -> all_from (i :: seen) (List.concat_map (fun (_, args) -> List.concat_map (needs ~at:(place i) ~strict:false) args) (alternatives i) @ rest)
  in
  let recursive i = List.exists (fun (_, args) -> List.exists (fun t -> List.memq i (all_from [] (needs ~at:(place i) ~strict:false t))) args) (alternatives i) in
  (* how deep the shallowest value is: at the end of its depth, a generator takes only what is shallower than itself *)
  let rec height seen i =
    if List.memq i seen then max_int
    else List.fold_left min max_int (List.map (fun (_, args) -> height_of (i :: seen) i args) (alternatives i))
  and height_of seen i args =
    match List.fold_left max (-1) (List.map (height seen) (List.concat_map (needs ~at:(place i) ~strict:true) args)) with
    | h when h = max_int -> max_int
    | h -> h + 1
  in
  let rec go ~at ~depth t =
    let self = go ~at ~depth in
    let several name l = eapply ~loc (gen ~loc name) (List.map self l) in
    let depends l = depth <> None && List.exists (fun t -> List.exists recursive (needs ~at ~strict:false t)) l in
    match t.ptyp_desc with
    | Ptyp_tuple l -> product ~at ~depth l (fun values -> pexp_tuple ~loc values)
    | Ptyp_variant (fields, _, None) ->
      let of_field f =
        match f.prf_desc with
        | Rtag (name, true, []) -> [%expr Hunt_prop.Gen.pure ([%e pexp_variant ~loc name.txt None] : [%t t])]
        | Rtag (name, false, [ a ]) -> [%expr Hunt_prop.Gen.map (fun x -> ([%e pexp_variant ~loc name.txt (Some [%expr x])] : [%t t])) [%e self a]]
        | _ -> raise (Unknown t)
      in
      [%expr Hunt_prop.Gen.oneof [%e elist ~loc (List.map of_field fields)]]
    | _ -> (
      match resolve ~at t with
      | `Own g -> pexp_ident ~loc { txt = g; loc }
      | `Definition (d, args) ->
        let i, _ = instance d args in
        let deeper = match depth with Some _ when recursive i -> [%expr n / 2] | Some _ -> [%expr n] | None -> [%expr 0] in
        (match depth with
         | None when recursive i -> [%expr Hunt_prop.Gen.bind (Hunt_prop.Gen.int_range 0 12) [%e evar ~loc i.name]]
         | _ -> [%expr Hunt_prop.Gen.delay (fun () -> [%e evar ~loc i.name] [%e deeper])])
      | `Same_as (d, args, t) -> go ~at:d.it.ptype_loc ~depth (substitute (vars d args) t)
      | `Elsewhere (Lident n, []) when List.mem n base -> gen ~loc n
      | `Elsewhere (Lident (("list" | "array") as n), [ a ]) when depends [ a ] -> [%expr if n <= 0 then Hunt_prop.Gen.pure [%e if n = "list" then [%expr []] else [%expr [||]]] else [%e gen ~loc (n ^ "_size")] (Hunt_prop.Gen.int_range 0 4) [%e self a]]
      | `Elsewhere (Lident "option", [ a ]) when depends [ a ] -> [%expr if n <= 0 then Hunt_prop.Gen.pure None else Hunt_prop.Gen.option [%e self a]]
      | `Elsewhere (Lident (("list" | "array" | "option") as n), ([ _ ] as l)) | `Elsewhere (Lident ("result" as n), ([ _; _ ] as l)) -> several n l
      (* a type of another file: M.t is generated by M.gen, u by gen_u *)
      | `Elsewhere (Ldot (m, "t"), []) -> pexp_ident ~loc { txt = Ldot (m, "gen"); loc = t.ptyp_loc }
      | `Elsewhere (Ldot (m, n), []) -> pexp_ident ~loc { txt = Ldot (m, "gen_" ^ n); loc = t.ptyp_loc }
      | `Elsewhere (Lident n, []) when at == loc -> pexp_ident ~loc { txt = Lident ("gen_" ^ n); loc = t.ptyp_loc }
      | _ -> raise (Unknown t))
  (* all of them, made into one value *)
  and product ~at ~depth types make =
    let names = List.mapi (fun i _ -> Printf.sprintf "x%d" i) types in
    let value = make (List.map (evar ~loc) names) in
    let rec nest = function
      | [] -> (gen ~loc "unit", [%pat? ()])
      | [ (t, x) ] -> (go ~at ~depth t, pvar ~loc x)
      | (t, x) :: rest -> let g, p = nest rest in ([%expr Hunt_prop.Gen.pair [%e go ~at ~depth t] [%e g]], [%pat? [%p pvar ~loc x], [%p p]])
    in
    match types with
    | [] -> [%expr Hunt_prop.Gen.pure [%e value]]
    | _ -> let g, p = nest (List.combine types names) in [%expr Hunt_prop.Gen.map (fun [%p p] -> [%e value]) [%e g]]
  in
  let define i =
    let at = place i in
    let beside name = { txt = Declared.beside ~from:loc i.d name; loc } in
    let typ = ptyp_constr ~loc (beside i.d.it.ptype_name.txt) (List.map (fun _ -> ptyp_any ~loc) i.args) in
    let typed e = pexp_constraint ~loc e typ in
    let record l ~path values = pexp_record ~loc (List.map2 (fun l v -> ((if path then beside l.pld_name.txt else { txt = Lident l.pld_name.txt; loc }), v)) l values) None in
    let alternative (c, args) =
      product ~at ~depth:(Some ()) args (fun values ->
          typed
            (match c, i.d.it.ptype_kind with
             | None, Ptype_record l -> record l ~path:true values
             | Some c, _ ->
               let arg = match c.pcd_args, values with _, [] -> None | Pcstr_record l, _ -> Some (record l ~path:false values) | _, [ v ] -> Some v | _ -> Some (pexp_tuple ~loc values) in
               pexp_construct ~loc (beside c.pcd_name.txt) arg
             | None, _ -> assert false))
    in
    let any_of l = match l with [ one ] -> alternative one | l -> [%expr Hunt_prop.Gen.oneof [%e elist ~loc (List.map alternative l)]] in
    let all = alternatives i in
    let own = height [] i in
    if own = max_int then raise (Unknown whole);
    let shallow = List.filter (fun (_, args) -> height_of [ i ] i args <= own) all in
    let body = if List.compare_lengths shallow all = 0 then any_of all else [%expr if n <= 0 then [%e any_of shallow] else [%e any_of all]] in
    value_binding ~loc ~pat:(pvar ~loc i.name) ~expr:[%expr fun n -> [%e body]]
  in
  try
    let result = go ~at:loc ~depth:None whole in
    (* defining one may call for another *)
    let rec definitions done_ =
      match List.filteri (fun k _ -> k >= List.length done_) !instances with [] -> done_ | more -> definitions (done_ @ List.map define more)
    in
    match definitions [] with
    | [] -> result
    | l ->
      { (pexp_let ~loc Recursive l result) with
        pexp_attributes = [ attribute ~loc ~name:{ txt = "ocaml.warning"; loc } ~payload:(PStr [ pstr_eval ~loc (estring ~loc "-a") [] ]) ] }
  with Exit -> raise (Unknown whole)
