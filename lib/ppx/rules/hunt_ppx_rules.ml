open Ppxlib

let extension what expand =
  Context_free.Rule.extension
    (Extension.V3.declare_inline what Extension.Context.structure_item
       Ast_pattern.(__)
       (fun ~ctxt payload -> expand ~loc:(Expansion_context.Extension.extension_point_loc ctxt) payload))

(* one registration: [let () = <register> <case> <argument>], or nothing *)
let registering what ~form expand =
  extension what (fun ~loc payload -> if Strip.dropped () then [] else [ expand ~loc (Case.of_payload ~loc ~what ~form payload) ])

(** [let%test "adds up" = add 1 2 = 3] is an inline unit test of a function, a module, a component: a condition
    that must hold, at the bottom of the file it is about. A failing comparison shows both sides. *)
let test =
  registering "test" ~form:"<bool>" (fun ~loc case ->
      [%stri let () = Hunt_unit.Ppx.test [%e Case.record case] (fun () -> [%e Condition.watch case.binding.pvb_expr])])

(** [let%test_unit "parses" = check "one" (parse "1" = Some 1)] is a unit test of several steps: it fails by raising. *)
let test_unit =
  registering "test_unit" ~form:"<unit, raising to fail>" (fun ~loc case ->
      [%stri let () = Hunt_unit.Ppx.test_unit [%e Case.record case] (fun () -> [%e case.binding.pvb_expr])])

(** [let%prop "decode undoes encode" = fun (s : string) -> decode (encode s) = s] is a property: it must hold for many
    generated values, and a failure is shrunk to the smallest one. The argument types choose the generator. *)
let prop =
  registering "prop" ~form:"fun (x : t) -> <bool>" (fun ~loc case ->
      [%stri let () = Hunt_unit.Ppx.test_unit [%e Case.record case] (fun () -> [%e Property.run case])])

(** [let%golden "the receipt" = render order [@@is {|...|}]] compares a text with the one accepted before; [dune promote]
    writes it. *)
let golden =
  registering "golden" ~form:"<string>" (fun ~loc case ->
      let binding = case.binding in
      let at, expected =
        match binding.pvb_attributes with
        | [] -> ({ binding.pvb_expr.pexp_loc with loc_start = binding.pvb_expr.pexp_loc.loc_end }, [%expr None])
        | [ { attr_name = { txt = "is"; _ };
              attr_payload = PStr [ { pstr_desc = Pstr_eval (({ pexp_desc = Pexp_constant (Pconst_string _); _ } as text), _); _ } ]; _ } ] ->
          (text.pexp_loc, [%expr Some [%e text]])
        | a :: _ -> Location.raise_errorf ~loc:a.attr_loc "let%%golden takes its answer as [@@@@is {|...|}]; dune promote writes it"
      in
      [%stri let () = Hunt_unit.Ppx.golden [%e Case.record case] [%e Case.span at] [%e expected] (fun () -> [%e binding.pvb_expr])])

(* the kinds of test that run against a whole program: the binding is the test's own function *)
let scenario what ~form register =
  registering what ~form (fun ~loc case -> [%stri let () = [%e register ~loc] [%e Case.record case] [%e case.binding.pvb_expr]])

(** [let%http "the front page is there" = fun () -> get "/" ~expect:[ status 200 ]] is an HTTP test: requests to the running
    server, and what its answers must be: status, headers, cookies, JSON, body. *)
let http = scenario "http" ~form:"fun () -> <checks>" (fun ~loc -> [%expr Hunt.Http.Ppx.suite])
(** [let%browser "sign in" = fun page -> page |> goto "/login" |> fill "label=Email" "a@b.example"] is a
    browser test: it drives a real Chrome through the running app, page by page: click, type, expect what shows. *)
let browser = scenario "browser" ~form:"fun page -> <steps>" (fun ~loc -> [%expr Hunt.Browser.Ppx.test])
(** [let%system "a second start is refused" = fun sandbox -> ...] is a system test: whole programs with their processes,
    files and ports, all cleaned up afterwards. *)
let system = scenario "system" ~form:"fun sandbox -> <steps>" (fun ~loc -> [%expr Hunt.System.Ppx.test])
(** [let%system_manual "wipes the cache" = fun sandbox -> ...] is a system test that runs only with [--manual]. *)
let system_manual = scenario "system_manual" ~form:"fun sandbox -> <steps>" (fun ~loc -> [%expr Hunt.System.Ppx.manual])

(* A fixture without parameters is computed when its module starts, in every binary that keeps tests, so it
   has to be written out: a computation could cost time at every start, or raise before anything runs. *)
let rec written_out e =
  match e.pexp_desc with
  | Pexp_constant _ | Pexp_ident _ | Pexp_function _ -> true
  | Pexp_construct (_, arg) | Pexp_variant (_, arg) -> Option.fold ~none:true ~some:written_out arg
  | Pexp_tuple es | Pexp_array es -> List.for_all written_out es
  | Pexp_record (fields, base) -> List.for_all (fun (_, e) -> written_out e) fields && Option.fold ~none:true ~some:written_out base
  | Pexp_constraint (e, _) | Pexp_coerce (e, _, _) -> written_out e
  | _ -> false

let check_written_out vb =
  if not (written_out vb.pvb_expr) then
    Location.raise_errorf ~loc:vb.pvb_loc
      "let%%fixture: this would be computed whenever the module starts. Write the value out, or make it a function: \
       let%%fixture name () = ..."

(** [let%fixture order = { id = 1; items = [] }] is a value only tests use; it leaves a release build with them. So do the
    types, exceptions and modules that only they use: [type%fixture order = { id : int }], [exception%fixture Late],
    [module%fixture Orders = Make (Memory)]. *)
let fixture =
  extension "fixture" (fun ~loc -> function
    | PStr [ ({ pstr_desc = Pstr_value _ | Pstr_type _ | Pstr_typext _ | Pstr_exception _ | Pstr_module _ | Pstr_recmodule _; _ } as item) ] ->
      let rec check item =
        match item.pstr_desc with
        | Pstr_value (_, bindings) -> List.iter check_written_out bindings
        | Pstr_module { pmb_expr = { pmod_desc = Pmod_structure items; _ }; _ } -> List.iter check items
        | _ -> ()
      in
      check item;
      if Strip.dropped () then [] else [ item ]
    | _ -> Location.raise_errorf ~loc "write it as: let%%fixture name = <value>, or type%%fixture, exception%%fixture, module%%fixture")

let rules = [ test; test_unit; prop; golden; fixture; http; browser; system; system_manual ]
let doctests = Doctest.expand
let dropped = Strip.dropped

let is_test item =
  match item.pstr_desc with
  | Pstr_extension (({ txt = "test" | "test_unit" | "prop" | "golden" | "fixture" | "http" | "browser" | "system" | "system_manual"; _ }, _), _) -> true
  | _ -> false

let register ?check name =
  Driver.register_transformation name ~rules ~impl:doctests ~preprocess_impl:(fun str -> Option.iter (fun check -> check str) check; Declared.remember str; str)
