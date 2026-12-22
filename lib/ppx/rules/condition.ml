open Ppxlib
open Ast_builder.Default

(* The condition keeps its meaning and its types: each comparison still applies its own operator, whatever the
   scope calls (=), through a function that notes both sides when the answer is false. It is passed as
   [compare span (=) a b], so the operator is typed before its operands, as it was. *)

let is_comparison = function
  | Lident ("=" | "<>" | "==" | "!=" | "<" | ">" | "<=" | ">=") | Ldot (_, "equal") -> true
  | _ -> false

let rec watch e =
  let loc = e.pexp_loc in
  let into desc = { e with pexp_desc = desc } in
  match e.pexp_desc with
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt = Lident "&&"; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) ->
    into (Pexp_apply (op, [ (Nolabel, watch a); (Nolabel, watch b) ]))
  | Pexp_apply (({ pexp_desc = Pexp_ident { txt; _ }; _ } as op), [ (Nolabel, a); (Nolabel, b) ]) when is_comparison txt ->
    [%expr Hunt_unit.Ppx.compare [%e Case.span loc] [%e op] [%e a] [%e b]]
  (* where the value of the whole is the value of a part, watch the part *)
  | Pexp_let (r, bindings, body) -> into (Pexp_let (r, bindings, watch body))
  | Pexp_sequence (first, body) -> into (Pexp_sequence (first, watch body))
  | Pexp_open (o, body) -> into (Pexp_open (o, watch body))
  | Pexp_letmodule (n, m, body) -> into (Pexp_letmodule (n, m, watch body))
  | Pexp_ifthenelse (c, a, Some b) -> into (Pexp_ifthenelse (c, watch a, Some (watch b)))
  | Pexp_match (subject, cases) -> into (Pexp_match (subject, List.map case cases))
  | Pexp_try (body, cases) -> into (Pexp_try (watch body, List.map case cases))
  | Pexp_construct ({ txt = Lident "true"; _ }, None) | Pexp_unreachable | Pexp_extension _ -> e
  | _ -> eapply ~loc [%expr Hunt_unit.Ppx.leaf] [ Case.span loc; e ]

and case c = { c with pc_rhs = watch c.pc_rhs }
