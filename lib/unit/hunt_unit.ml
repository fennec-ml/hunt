module Text = Text
module Env = Env
module Term = Term
module Diff = Diff
module Show = Show
module Build = Build
module Source = Source
module Golden = Golden
module Budget = Budget
module Cli = Cli
module Report = Report
include Text

(* ── what a failure says ── *)

exception Check_failed of string

let fail message = raise (Check_failed message)
let check what cond = if not cond then fail ("check failed: " ^ what)

let differ ?show expected got =
  if Show.is_string expected && Show.is_string got then Diff.strings ~expected:(Obj.magic expected : string) ~got:(Obj.magic got : string)
  else
    let show = Option.value show ~default:Show.value in
    Diff.strings ~expected:(show expected) ~got:(show got)

let check_eq ?show ?(equal = ( = )) what ~expected ~got = if not (equal expected got) then fail (what ^ "\n" ^ differ ?show expected got)

let check_raises what expected f =
  match f () with
  | _ -> fail (what ^ ": nothing was raised")
  | exception e when expected e -> ()
  | exception e -> fail (Printf.sprintf "%s: raised %s" what (Printexc.to_string e))

let describe = function
  | Check_failed m | Failure m -> m
  | Golden.Mismatch { expected; got; how } -> Golden.explain ~expected ~got ~how
  | e -> (
    let what = Printexc.to_string e in
    match Printexc.get_backtrace () with "" -> what | trace -> what ^ "\n" ^ String.trim trace)

(* ── registration ── *)

type case = { library : string; name : string; file : string; line : int; budget : float }
type entry = { case : case; body : unit -> unit }

let registered : entry list ref = ref []
let add case body = registered := { case; body } :: !registered
let count () = List.length !registered

let by_hand name =
  let budget = match Budget.of_name name with Ok b -> Option.value b ~default:0. | Error m -> invalid_arg ("hunt: " ^ m) in
  { library = ""; name; file = ""; line = 0; budget }

let test name body = add (by_hand name) (fun () -> if not (body ()) then fail "false")
let test_unit name body = add (by_hand name) body

(* ── what the ppx generates ── *)

module Ppx = struct
  (* the leaf of the running test's condition that came out false *)
  type miss = { span : Source.span; sides : (Obj.t * Obj.t) option }

  let miss = ref None

  let leaf span cond =
    if not cond then miss := Some { span; sides = None };
    cond

  let compare span op a b =
    let holds = op a b in
    if not holds then miss := Some { span; sides = Some (Obj.repr a, Obj.repr b) };
    holds

  let explain file =
    match !miss with
    | None -> "false"
    | Some { span; sides } -> (
      let source = match Source.text ~file span with Some s -> s | None -> Printf.sprintf "line %d" (Source.line span) in
      match sides with
      | None -> if source = "false" then "false" else "false: " ^ source
      | Some (a, b) when Show.is_string a && Show.is_string b && (String.contains (Obj.obj a) '\n' || String.contains (Obj.obj b) '\n') ->
        Printf.sprintf "%s\n- left\n+ right\n%s" source (Diff.render ~expected:(Obj.obj a) ~got:(Obj.obj b) ())
      | Some (a, b) -> Printf.sprintf "%s\nleft:  %s\nright: %s" source (Show.value a) (Show.value b))

  let test case body =
    add case (fun () ->
        miss := None;
        if not (body ()) then fail (explain case.file))

  let test_unit = add
  let golden case at expected body = add case (fun () -> Golden.inline ~file:case.file ~at ~expected (body ()))
end

(* ── which tests a run owns ──
   A library's inline tests belong to that library's runner. A program that links the library has its tests registered too,
   and runs them only when asked to, and only if the library has no runner. *)

let belongs ~library ~libraries { case; _ } =
  case.library = "" || match library with Some l -> String.equal case.library l | None -> libraries && not (Build.has_own_runner case.file)

(* dune compiles a library's runner in .<library>.inline-tests/ *)
let inline_library file =
  match List.rev (String.split_on_char '/' file) with
  | _ :: dir :: _ when String.length dir > 14 && dir.[0] = '.' && String.ends_with ~suffix:".inline-tests" dir ->
    Some (String.sub dir 1 (String.length dir - 14))
  | _ -> None

(* ── the run ── *)

let budget_of { case; _ } = if case.budget > 0. then case.budget else if case.library <> "" then Budget.default_ms else infinity
let at case = if case.file = "" then "" else Printf.sprintf "%s:%d" case.file case.line

let attempt body = match body () with () -> Ok () | exception e -> Error e

let plural n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")

let run_entries ~libraries (o : Cli.t) entries =
  Budget_clock.with_lock @@ fun lock ->
  let home = Sys.getcwd () in
  Fun.protect ~finally:(fun () -> if libraries then Sys.chdir home) @@ fun () ->
  let passed = ref 0 and failed = ref 0 and changed = ref 0 and stop = ref false and timings = ref [] in
  let record e outcome ms =
    let c = e.case in
    timings := (ms, c.name) :: !timings;
    let budget = budget_of e in
    let report outcome = Report.add { tier = "unit"; name = c.name; file = c.file; line = c.line; ms; outcome } in
    let bad detail =
      stop := o.bail;
      report (Failed detail);
      Term.out (Term.verdict_line ~ok:false ~at:(at c) c.name ms ^ Term.indent detail)
    in
    match outcome with
    | Error (Golden.Mismatch _ as m) -> incr changed; bad (describe m)
    | Error m -> incr failed; bad (describe m)
    | Ok () when ms > budget ->
      incr failed;
      bad (Printf.sprintf "over its time budget: %.1f ms > %.0f ms, twice. Make it fast, or give it its own with a reason: \"... [budget <n>ms: <why>]\"" ms budget)
    | Ok () ->
      incr passed;
      report Passed;
      if o.verbose then Term.out (Term.verdict_line ~ok:true ~at:(at c) c.name ms)
  in
  let again = Queue.create () in
  (* one test's closing reading is the next one's opening reading *)
  let mark = ref (Budget_clock.read ()) in
  List.iter
    (fun e ->
      if not !stop then begin
        if libraries then Build.enter_library e.case.file;
        if Budget_clock.first lock then mark := Budget_clock.read ();
        let start = !mark in
        let outcome = attempt e.body in
        let stop_ = Budget_clock.read () in
        let ms = Budget_clock.own_ms start stop_ in
        Budget_clock.after_first lock stop_;
        (match outcome with
         | Ok () when ms > budget_of e -> Queue.add (e, ms) again
         | _ -> record e outcome ms);
        mark := if outcome = Ok () && not o.verbose then stop_ else Budget_clock.read ()
      end)
    entries;
  Queue.iter
    (fun (e, before) ->
      if libraries then Build.enter_library e.case.file;
      if not !stop then
        Budget_clock.alone lock (fun () ->
            let start = Budget_clock.read () in
            let outcome = attempt e.body in
            let ms = Budget_clock.own_ms start (Budget_clock.read ()) in
            (outcome, Float.min before ms))
        |> fun (outcome, ms) -> record e outcome ms)
    again;
  (!passed, !failed, !changed, !timings)

let summary ~passed ~failed ~changed ~skipped timings =
  let total = List.fold_left (fun a (ms, _) -> a +. ms) 0. timings in
  let slowest =
    List.sort (fun (a, _) (b, _) -> compare (b : float) a) timings |> List.filteri (fun i (ms, _) -> i < 3 && ms >= 1.)
  in
  let head =
    if failed + changed = 0 then Term.paint Green (Printf.sprintf "%s passed in %.1f ms" (plural passed "test") total)
    else
      Term.paint Red
        (String.concat ", "
           (List.filter_map Fun.id
              [ (if failed > 0 then Some (Printf.sprintf "%d of %s failed" failed (plural (passed + failed + changed) "test")) else None);
                (if changed > 0 then Some (plural changed "golden" ^ " to accept") else None) ])
         ^ Printf.sprintf " in %.1f ms" total)
  in
  let notes =
    (if skipped > 0 then [ Printf.sprintf "%d skipped" skipped ] else [])
    @ if slowest = [] then [] else [ "slowest " ^ String.concat ", " (List.map (fun (ms, n) -> Printf.sprintf "%s %.1fms" n ms) slowest) ]
  in
  Printf.sprintf "  %s%s\n" head (String.concat "" (List.map (fun n -> Term.paint Dim (" · " ^ n)) notes))

let program () = match List.rev (String.split_on_char '/' Sys.executable_name) with p :: _ -> p | [] -> "tests"

(* ── the other kinds of test ──
   The hunt library runs tests against whole programs. Linked in, it joins this runner, so one stanza and one command
   line serve every kind; this library stays free of what that takes. *)

type beyond = { libraries : unit -> string list; run : library:string option -> Cli.t -> int option }

let beyond = ref { libraries = (fun () -> []); run = (fun ~library:_ _ -> None) }

let run_units ~library ~libraries ~promote (o : Cli.t) own =
  let chosen = List.filter (fun e -> Cli.named o e.case.name && Cli.from_file o e.case.file) own in
  if o.list then begin
    List.iter (fun e -> Printf.printf "unit  %s  %s\n" e.case.name (at e.case)) chosen;
    Some 0
  end
  else if chosen = [] then None
  else begin
    let passed, failed, changed, timings = run_entries ~libraries o chosen in
    let written = changed = 0 || Golden.write_corrections () in
    Term.out ((if failed + changed > 0 then "\n" else "") ^ summary ~passed ~failed ~changed ~skipped:(List.length own - List.length chosen) timings);
    if libraries && List.compare_lengths chosen own = 0 then
      List.iter
        (fun dir -> Term.out (Printf.sprintf "  nobody runs the tests of %s: name it in this runner's (libraries), or give it (inline_tests)\n" dir))
        (Strays.find ~files:(List.map (fun e -> e.case.file) !registered));
    Report.write ~runner:(match library with Some l -> "unit-" ^ l | None -> "unit-" ^ program ());
    (* dune compares the .corrected file next, and that is what fails *)
    Some (if failed > 0 || (changed > 0 && not (written && (promote || Golden.updating ()))) then 1 else 0)
  end

let run ?library ?(libraries = false) ?(promote = false) ?options:o () =
  Sys_stubs.setenv "HUNT_RUNNING" "1";
  let o = match o with Some o -> o | None -> Cli.get () in
  let others = if library = None then List.filter (( <> ) "") (!beyond.libraries ()) else [] in
  let mine e = belongs ~library ~libraries e || List.mem e.case.library others in
  let own = List.rev (List.filter mine !registered) in
  if not promote then Golden.accept := "HUNT_UPDATE=1";
  let units = run_units ~library ~libraries ~promote o own in
  let rest = if o.bail && units = Some 1 then None else !beyond.run ~library o in
  match units, rest with
  | None, None ->
    let elsewhere = !beyond.libraries () in
    let some = own <> [] || match library with Some l -> List.mem l elsewhere | None -> elsewhere <> [] in
    if some && (library = None || Cli.filtered_by_hand o) then (Term.out "  no test matches\n"; 3)
    (* a release build strips a library's tests: nothing to run is right there, and wrong in a program that is nothing but
       tests *)
    else if library <> None then 0
    else (Term.out "  no tests in this program: the library they are in was not linked whole (it wants (library_flags (-linkall))), or the build stripped them (a release build does; (pps hunt.ppx -hunt-keep) keeps them)\n"; 1)
  | _ -> if units = Some 1 || rest = Some 1 then 1 else 0
