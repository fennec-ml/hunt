module Print = QCheck2.Print

(* mistakes show at a handful of elements, or at a thousand *)
module Gen = struct
  include QCheck2.Gen

  let size = bind (int_range 1 20) (fun k -> int_range 0 (if k <= 10 then 8 else if k < 20 then 60 else 1000))
  let list g = list_size size g
  let array g = array_size size g
  let string = string_size size
  let bytes = bytes_size size
end

module Env = Hunt_unit.Env

let number name = Option.bind (Env.get name) int_of_string_opt
let cases = lazy (Option.value (number "HUNT_COUNT") ~default:100)
let seed = lazy (Option.value (number "HUNT_SEED") ~default:0)

let forall ?count ?print gen holds = QCheck2.Test.make ~count:(max (Option.value count ~default:100) (Lazy.force cases)) ?print gen holds
let assume = QCheck2.assume

let agree ?count ?print ?(show = Hunt_unit.Show.value) gen reference candidate =
  forall ?count ?print gen (fun x ->
      let expected = reference x and got = candidate x in
      expected = got || QCheck2.Test.fail_reportf "they disagree\n%s" (Hunt_unit.Diff.strings ~expected:(show expected) ~got:(show got)))

let again () = match Lazy.force seed with 0 -> "" | s -> Printf.sprintf "\nseed: HUNT_SEED=%d" s

(* what a reader needs of QCheck's report: the smallest input, and what became of it *)
let explain ~shrinks ~input rest = Printf.sprintf "false for\n%s%s%s%s" input (if shrinks > 0 then Printf.sprintf "\n(made smaller in %d steps)" shrinks else "") rest (again ())

(* what became of the smallest value, asked once more *)
let reason ~file cell x =
  match Hunt_unit.Ppx.judge ~file (fun () -> QCheck2.Test.get_law cell x) with
  | Ok () | (exception _) -> []
  | Error why -> [ why ]

let run ~file cell =
  let print x = match QCheck2.Test.get_print_opt cell with Some print -> print x | None -> "(an input without a printer: pass ~print)" in
  let input (c : _ QCheck2.TestResult.counter_ex) = print c.instance in
  (* One that has no end for a value fails with that one. To QCheck it would be a value like others that fail, to be made smaller by
     running it again and again. *)
  let tried = ref None in
  let stop () =
    match Hunt_unit.Ppx.said (), !tried with
    | "", _ | _, None -> ()
    | said, Some x -> raise (Hunt_unit.Endless (Printf.sprintf "%s\nfor\n%s%s" said (print x) (again ())))
  in
  let watch _ _ event = stop (); match event with QCheck2.Test.Testing x -> tried := Some x | _ -> () in
  let result = QCheck2.Test.check_cell ~handler:watch ~rand:(Random.State.make [| Lazy.force seed |]) cell in
  stop ();
  match QCheck2.TestResult.get_state result with
  | Success -> ()
  | Failed { instances = c :: _ } ->
    let said = match List.filter (( <> ) "") c.msg_l with [] -> reason ~file cell c.instance | said -> said in
    Hunt_unit.fail (explain ~shrinks:c.shrink_steps ~input:(input c) (match said with [] -> "" | l -> "\n" ^ String.concat "\n" l))
  | Failed { instances = [] } -> Hunt_unit.fail "false"
  | Failed_other { msg } -> Hunt_unit.fail msg
  | Error { instance = c; exn; backtrace } ->
    let trace = String.trim backtrace in
    Hunt_unit.fail (explain ~shrinks:c.shrink_steps ~input:(input c) ("\nraised " ^ Hunt_unit.describe exn ^ if trace = "" then "" else "\n" ^ trace))

let check ~name ~file ?print gen holds =
  run ~file (QCheck2.Test.make_cell ~name ~count:(Lazy.force cases) ?print gen holds)

let check_named ~name ~file (QCheck2.Test.Test cell) =
  QCheck2.Test.set_name cell name;
  run ~file cell
