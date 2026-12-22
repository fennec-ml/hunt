module Gen = QCheck2.Gen
module Print = QCheck2.Print
(* What let%prop derives from types. QCheck's own lists and strings run to 10,000 elements, which is where nearly all the
   time of such a property went; mistakes show at a handful, or at a thousand. *)
module Sized = struct
  include Gen

  let size = bind (int_range 1 20) (fun k -> int_range 0 (if k <= 10 then 8 else if k < 20 then 60 else 1000))
  let list g = list_size size g
  let array g = array_size size g
  let string = string_size size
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

let run cell =
  let result = QCheck2.Test.check_cell ~rand:(Random.State.make [| Lazy.force seed |]) cell in
  let input (c : _ QCheck2.TestResult.counter_ex) =
    match QCheck2.Test.get_print_opt cell with Some print -> print c.instance | None -> "(an input without a printer: pass ~print)"
  in
  match QCheck2.TestResult.get_state result with
  | Success -> ()
  | Failed { instances = c :: _ } ->
    let said = List.filter (( <> ) "") c.msg_l in
    Hunt_unit.fail (explain ~shrinks:c.shrink_steps ~input:(input c) (match said with [] -> "" | l -> "\n" ^ String.concat "\n" l))
  | Failed { instances = [] } -> Hunt_unit.fail "false"
  | Failed_other { msg } -> Hunt_unit.fail msg
  | Error { instance = c; exn; backtrace } ->
    let trace = String.trim backtrace in
    Hunt_unit.fail (explain ~shrinks:c.shrink_steps ~input:(input c) ("\nraised " ^ Hunt_unit.describe exn ^ if trace = "" then "" else "\n" ^ trace))

let check ~name ?print gen holds =
  run (QCheck2.Test.make_cell ~name ~count:(Lazy.force cases) ?print gen holds)

let check_named ~name (QCheck2.Test.Test cell) =
  QCheck2.Test.set_name cell name;
  run cell

let uncurry2 f (a, b) = f a b
let uncurry3 f (a, b, c) = f a b c
let uncurry4 f (a, b, c, d) = f a b c d
