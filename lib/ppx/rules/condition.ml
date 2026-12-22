open Ppxlib
open Ast_builder.Default

(* The condition keeps its meaning and its types. A part is passed on to a function of [Hunt_unit.Ppx] that calls it and notes
   what it was given when the answer is false: [compare span (=) a b], [given span (fun a -> List.mem "x" a) roles]. What is
   called comes before its arguments, so its type is known when theirs are found, as it was; and each comparison is the one in
   scope, whatever that calls (=). *)

(* ── what the source gives away of a value's type ── *)

(* the arguments with a written type, of the functions around *)
let arguments : (string * core_type) list ref = ref []

let rec shape e : Hunt_unit.Show.shape =
  let at = e.pexp_loc in
  match e.pexp_desc with
  | Pexp_construct ({ txt = Lident ("true" | "false"); _ }, None) -> Bool
  | Pexp_construct ({ txt = Lident "()"; _ }, None) -> Unit
  | Pexp_construct ({ txt = Lident "None"; _ }, None) -> Option Any
  | Pexp_construct ({ txt = Lident "Some"; _ }, Some e) -> Option (shape e)
  | Pexp_construct ({ txt = Lident "Ok"; _ }, Some e) -> Result (shape e, Any)
  | Pexp_construct ({ txt = Lident "Error"; _ }, Some e) -> Result (Any, shape e)
  | Pexp_construct ({ txt = Lident "[]"; _ }, None) -> List Any
  | Pexp_construct ({ txt = Lident "::"; _ }, Some { pexp_desc = Pexp_tuple [ hd; tl ]; _ }) -> merge (List (others (shape hd))) (shape tl)
  | Pexp_array es -> List (List.fold_left (fun s e -> merge s (others (shape e))) Hunt_unit.Show.Any es)
  | Pexp_construct ({ txt; _ }, arg) -> (
    match Declared.shape_of_constructor ~at txt, arg with
    | Any, None -> Constructor (Longident.last_exn txt, [])
    | Any, Some { pexp_desc = Pexp_tuple es; _ } -> Constructor (Longident.last_exn txt, List.map shape es)
    | Any, Some e -> Constructor (Longident.last_exn txt, [ shape e ])
    | known, _ -> known)
  | Pexp_variant (name, e) -> Variants [ (name, Option.map shape e) ]
  | Pexp_record (({ txt; _ }, _) :: _, _) -> Declared.shape_of_record ~at txt
  | Pexp_field (_, { txt; _ }) -> Declared.shape_of_field ~at txt
  | Pexp_tuple es -> Tuple (List.map shape es)
  | Pexp_constant (Pconst_char _) -> Char
  | Pexp_constraint (e, t) -> merge (Declared.shape ~at t) (shape e)
  | Pexp_open (_, e) -> shape e
  | Pexp_ident { txt = Lident x; _ } when List.mem_assoc x !arguments -> Declared.shape ~at (List.assoc x !arguments)
  | Pexp_ident { txt; _ } -> (
    match Declared.definition ~at txt with
    | Some ({ pexp_desc = Pexp_construct _ | Pexp_record _ | Pexp_variant _ | Pexp_tuple _ | Pexp_constraint _; _ } as e) -> shape e
    | _ -> Any)
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt; _ }; _ }, args) -> (
    match Declared.definition ~at txt with
    | Some { pexp_desc = Pexp_function (params, Some (Pconstraint t), Pfunction_body _); _ } when List.compare_lengths params args = 0 -> Declared.shape ~at t
    | _ -> Any)
  | _ -> Any

(* what is true of another value of the same type: not which constructor it is *)
and others : Hunt_unit.Show.shape -> Hunt_unit.Show.shape = function
  | Option s -> Option (others s)
  | Result (a, b) -> Result (others a, others b)
  | List s -> List (others s)
  | Tuple l -> Tuple (List.map others l)
  | Constructor _ -> Any
  | s -> s

and merge (a : Hunt_unit.Show.shape) (b : Hunt_unit.Show.shape) : Hunt_unit.Show.shape =
  match a, b with
  | Any, s | s, Any -> s
  | Option a, Option b -> Option (merge a b)
  | Result (a, b), Result (a', b') -> Result (merge a a', merge b b')
  | List a, List b -> List (merge a b)
  | Tuple a, Tuple b when List.compare_lengths a b = 0 -> Tuple (List.map2 merge a b)
  | Variants a, Variants b -> Variants (a @ b)
  | Constructor _, s -> s
  | a, _ -> a

let shape_argument ~loc s = Declared.constant ~loc s

(* ── watching ── *)

let is_comparison = function
  | Lident ("=" | "<>" | "==" | "!=" | "<" | ">" | "<=" | ">=") | Ldot (_, "equal") -> true
  | _ -> false

(* a value the reader cannot see in the source *)
let rec unseen e =
  match e.pexp_desc with
  | Pexp_ident { txt = Lident _ | Ldot _; _ } | Pexp_field _ | Pexp_apply _ -> true
  | Pexp_constraint (e, _) -> unseen e
  | _ -> false

(* its value again costs nothing and changes nothing *)
let rec plain e =
  match e.pexp_desc with
  | Pexp_ident _ -> true
  | Pexp_field (e, _) | Pexp_constraint (e, _) -> plain e
  | _ -> false

let spans locs = String.concat " " (List.map Case.span_text locs)

(* [e], where [args] is what it gets that nobody can see; at most three of them *)
let given ~loc ~whole args rebuilt =
  let args = List.filteri (fun i _ -> i < 3) (List.filter unseen args) in
  let given = [%expr Hunt_unit.Ppx.given] and called = [%expr Hunt_unit.Ppx.called] in
  let for_ e = match args, e.pexp_desc with [ _ ], _ -> e | l, Pexp_ident { txt = Ldot (m, n); _ } -> pexp_ident ~loc { txt = Ldot (m, n ^ string_of_int (List.length l)); loc } | _ -> e in
  let noted f rest = eapply ~loc f (shape_argument ~loc (Tuple (List.map shape args)) :: estring ~loc (spans (whole :: List.map (fun a -> a.pexp_loc) args)) :: rest) in
  if args = [] then None
  else if List.for_all plain args then Some (noted (for_ called) (rebuilt Fun.id :: args))
  else
    let names = List.mapi (fun i a -> (a, Printf.sprintf "__hunt_%d" i)) args in
    let call = rebuilt (fun a -> match List.find_opt (fun (a', _) -> a' == a) names with Some (_, n) -> evar ~loc n | None -> a) in
    Some (noted (for_ given) (List.fold_right (fun (_, n) body -> pexp_fun ~loc Nolabel None (pvar ~loc n) body) names call :: args))

let rec watch e =
  let loc = { e.pexp_loc with loc_ghost = true } in
  let into desc = { e with pexp_desc = desc } in
  let leaf () = [%expr Hunt_unit.Ppx.leaf [%e estring ~loc (spans [ e.pexp_loc ])] [%e e]] in
  match e.pexp_desc with
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "&&"; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) ->
    into (Pexp_apply (op, [ (Nolabel, watch a); (Nolabel, watch b) ]))
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "||"; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) ->
    [%expr let __hunt = Hunt_unit.Ppx.mark () in ([%e into (Pexp_apply (op, [ (Nolabel, watch a); (Nolabel, watch b) ]))]) && Hunt_unit.Ppx.back __hunt]
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) when is_comparison txt -> comparison ~loc ~whole:e.pexp_loc op a b
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "not"; _ }; _ } as not_), [ (Nolabel, inner) ]) -> (
    let not_ e = eapply ~loc not_ [ e ] in
    match inner.pexp_desc with
    | Pexp_apply (({ pexp_desc = Pexp_ident { txt; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) when is_comparison txt ->
      comparison ~loc ~whole:e.pexp_loc [%expr fun a b -> [%e not_ (eapply ~loc op [ evar ~loc "a"; evar ~loc "b" ])]] a b
    | _ -> Option.value (call ~loc ~whole:e.pexp_loc inner ~wrap:not_) ~default:(leaf ()))
  (* [List.equal Int.equal a b] *)
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Ldot (_, "equal"); _ }; _ } as op), [ (Nolabel, eq); (Nolabel, a); (Nolabel, b) ]) ->
    comparison ~loc ~whole:e.pexp_loc (eapply ~loc op [ eq ]) a b
  | Pexp_apply _ -> (
    match every ~loc ~whole:e.pexp_loc e with
    | Some e -> e
    | None -> Option.value (call ~loc ~whole:e.pexp_loc e ~wrap:Fun.id) ~default:(leaf ()))
  (* where the value of the whole is the value of a part, watch the part *)
  | Pexp_let (r, bindings, body) -> into (Pexp_let (r, bindings, watch body))
  | Pexp_sequence (first, body) -> into (Pexp_sequence (first, watch body))
  | Pexp_open (o, body) -> into (Pexp_open (o, watch body))
  | Pexp_letmodule (n, m, body) -> into (Pexp_letmodule (n, m, watch body))
  | Pexp_ifthenelse (c, a, Some b) -> into (Pexp_ifthenelse (c, watch a, Some (watch b)))
  | Pexp_match (subject, cases) -> into (Pexp_match (subject, List.map case cases))
  | Pexp_try (body, cases) -> into (Pexp_try (watch body, List.map case cases))
  | Pexp_construct ({ txt = Lident "true"; _ }, None) | Pexp_unreachable | Pexp_extension _ -> e
  | _ -> leaf ()

(* a function written out, by its result *)
and watch_function f =
  let around = !arguments in
  let typed p =
    match p.pparam_desc with
    | Pparam_val (_, None, { ppat_desc = Ppat_constraint ({ ppat_desc = Ppat_var x; _ }, t); _ }) -> Some (x.txt, t)
    | _ -> None
  in
  (match f.pexp_desc with Pexp_function (params, _, _) -> arguments := List.filter_map typed params @ around | _ -> ());
  Fun.protect ~finally:(fun () -> arguments := around) @@ fun () ->
  match f.pexp_desc with
  | Pexp_function (params, c, Pfunction_body body) -> { f with pexp_desc = Pexp_function (params, c, Pfunction_body (watch body)) }
  | Pexp_function (params, c, Pfunction_cases (cases, l, a)) -> { f with pexp_desc = Pexp_function (params, c, Pfunction_cases (List.map case cases, l, a)) }
  | _ -> f

and case c = { c with pc_rhs = watch c.pc_rhs }

and comparison ~loc ~whole op a b =
  let l = shape a and r = shape b in
  let at = estring ~loc (spans [ whole ]) in
  match merge l (others r), merge r (others l) with
  | Any, Any -> [%expr Hunt_unit.Ppx.compare [%e at] [%e op] [%e a] [%e b]]
  | l, r -> [%expr Hunt_unit.Ppx.compare_as [%e shape_argument ~loc l] [%e shape_argument ~loc r] [%e at] [%e op] [%e a] [%e b]]

(* a call by name, piped or not *)
and call ~loc ~whole e ~wrap =
  let rebuild args desc = given ~loc ~whole args (fun put -> wrap { e with pexp_desc = desc put }) in
  match e.pexp_desc with
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ } as op), [ (Nolabel, x); (Nolabel, f) ]) ->
    rebuild [ x ] (fun put -> Pexp_apply (op, [ (Nolabel, put x); (Nolabel, f) ]))
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "@@"; _ }; _ } as op), [ (Nolabel, f); (Nolabel, x) ]) ->
    rebuild [ x ] (fun put -> Pexp_apply (op, [ (Nolabel, f); (Nolabel, put x) ]))
  | Pexp_apply ({ pexp_desc = Pexp_ident { txt = Lident ("&&" | "||"); _ }; _ }, _) -> None
  | Pexp_apply (({ pexp_desc = Pexp_ident _; _ } as f), args) ->
    rebuild (List.map snd args) (fun put -> Pexp_apply (f, List.map (fun (l, a) -> (l, put a)) args))
  | _ -> None

(* [List.for_all f l] and [l |> List.for_all f]: f says which element it was, by its type where the list is written out *)
and every ~loc ~whole e =
  let is_for_all = function Ldot (Lident ("List" | "Array" | "Seq" | "String"), "for_all") -> true | _ -> false in
  let row f l =
    let element = match shape l with List s -> s | _ -> Any in
    [%expr Hunt_unit.Ppx.row [%e shape_argument ~loc element] [%e estring ~loc (spans [ whole ])] [%e watch_function f]]
  in
  match e.pexp_desc with
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt; _ }; _ } as for_all), [ (Nolabel, f); (Nolabel, l) ]) when is_for_all txt ->
    Some { e with pexp_desc = Pexp_apply (for_all, [ (Nolabel, row f l); (Nolabel, l) ]) }
  | Pexp_apply
      ( ({ pexp_desc = Pexp_ident { txt = Lident "|>"; _ }; _ } as pipe),
        [ (Nolabel, l); (Nolabel, ({ pexp_desc = Pexp_apply (({ pexp_desc = Pexp_ident { txt; _ }; _ } as for_all), [ (Nolabel, f) ]); _ } as partial)) ] )
    when is_for_all txt ->
    Some { e with pexp_desc = Pexp_apply (pipe, [ (Nolabel, l); (Nolabel, { partial with pexp_desc = Pexp_apply (for_all, [ (Nolabel, row f l) ]) }) ]) }
  | _ -> None
