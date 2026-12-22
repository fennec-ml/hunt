open Ppxlib

(* the bodies of the {@ocaml[ … ]} blocks in a comment, those marked skip left out *)
let blocks doc =
  let index = Hunt_unit.Text.index_of in
  let rec go from acc =
    match index ~from doc "{@ocaml" with
    | None -> List.rev acc
    | Some tag -> (
      let after = tag + 7 in
      match index ~from:after doc "[" with
      | None -> List.rev acc
      | Some opening -> (
        match index ~from:opening doc "]}" with
        | None -> List.rev acc
        | Some closing ->
          let labels = String.sub doc after (opening - after) in
          let code = String.sub doc (opening + 1) (closing - opening - 1) in
          go (closing + 2) (if Hunt_unit.Text.contains labels "skip" then acc else code :: acc)))
  in
  go 0 []

let doc_string a =
  match a.attr_name.txt, a.attr_payload with
  | ("ocaml.doc" | "ocaml.text"), PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ }, _); _ } ] -> Some s
  | _ -> None

let docs item =
  let of_attributes = List.filter_map doc_string in
  match item.pstr_desc with
  | Pstr_value (_, vbs) -> List.concat_map (fun vb -> of_attributes vb.pvb_attributes) vbs
  | Pstr_type (_, tds) -> List.concat_map (fun td -> of_attributes td.ptype_attributes) tds
  | Pstr_primitive vd -> of_attributes vd.pval_attributes
  | Pstr_exception te -> of_attributes te.ptyexn_attributes
  | Pstr_module mb -> of_attributes mb.pmb_attributes
  | Pstr_attribute a -> Option.to_list (doc_string a)
  | _ -> []

(* a structure, or one expression; its locations point at the comment, so an error in it names the file *)
let parse ~loc code =
  let lexbuf () =
    let lb = Lexing.from_string code in
    Lexing.set_position lb { loc.loc_start with pos_bol = 0; pos_cnum = 0 };
    Lexing.set_filename lb loc.loc_start.pos_fname;
    lb
  in
  match Parse.implementation (lexbuf ()) with
  | items -> items
  | exception _ -> (
    match Parse.expression (lexbuf ()) with
    | e -> [ [%stri let () = ignore [%e e]] ]
    | exception _ -> Location.raise_errorf ~loc "this {@ocaml[...]} example does not parse ({@ocaml skip[...]} leaves one out)")

let test ~loc code =
  let open Ast_builder.Default in
  let body = pexp_letmodule ~loc { txt = None; loc } (pmod_structure ~loc (parse ~loc code)) [%expr ()] in
  let binding = value_binding ~loc ~pat:[%pat? _] ~expr:body in
  let case = Case.record { name = Printf.sprintf "example at line %d" loc.loc_start.pos_lnum; binding; loc } in
  [%stri let () = Hunt_unit.Ppx.test_unit [%e case] (fun () -> [%e body])]

(* after everything else, so an example sees the whole module *)
let expand str =
  if Strip.dropped () then str
  else
    match List.concat_map (fun item -> List.concat_map (fun doc -> List.map (test ~loc:item.pstr_loc) (blocks doc)) (docs item)) str with
    | [] -> str
    | tests -> str @ tests
