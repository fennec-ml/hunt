open Ppxlib
open Ast_builder.Default

(* dune names the library each file is compiled for; none for an executable *)
let library = ref None
let () = Driver.Cookies.add_simple_handler "library-name" Ast_pattern.(estring __) ~f:(fun v -> library := v)

type t = { name : string; binding : value_binding; loc : location }

let of_payload ~loc ~what ~form = function
  | PStr [ { pstr_desc = Pstr_value (Nonrecursive, [ ({ pvb_pat = { ppat_desc = Ppat_constant (Pconst_string (name, _, _)); _ }; _ } as binding) ]); _ } ] ->
    { name; binding; loc }
  | _ -> Location.raise_errorf ~loc "write it as: let%%%s \"what it shows\" = %s" what form

(* an all-constant record: static data, no code runs to build it *)
let record { name; loc; _ } =
  let budget =
    match Hunt_unit.Budget.of_name name with
    | Ok b -> Option.value b ~default:0.
    | Error m -> Location.raise_errorf ~loc "%s" m
  in
  let start = loc.loc_start in
  [%expr
    { Hunt_unit.library = [%e estring ~loc (Option.value !library ~default:"")];
      name = [%e estring ~loc name];
      file = [%e estring ~loc start.pos_fname];
      line = [%e eint ~loc start.pos_lnum];
      budget = [%e efloat ~loc (Printf.sprintf "%F" budget)] }]

let span_text (loc : location) =
  let col (p : position) = p.pos_cnum - p.pos_bol in
  let a = loc.loc_start and b = loc.loc_end in
  Printf.sprintf "%d:%d-%d:%d" a.pos_lnum (col a) b.pos_lnum (col b)

let span loc = estring ~loc (span_text loc)
