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
module Slots = Slots
module Moment = Moment
module Slowness = Slowness
module Html = Html
module Selector = Selector
module Page = Page
include Text
include Check
include Surroundings

let time = Moment.time
let at_time = Moment.at_time

include Registry

(* ── what the ppx generates ── *)

module Ppx = struct
  include Watch

  let test case body =
    add case (fun () -> Result.iter_error fail (judge ~file:case.file body))

  let test_unit = add
  let said = Alarm.said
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

let program () = match List.rev (String.split_on_char '/' Sys.executable_name) with p :: _ -> p | [] -> "tests"

(* ── the other kinds of test ──
   The hunt library runs tests against whole programs. Linked in, it joins this runner, so one stanza and one command
   line serve every kind; this library stays free of what that takes. *)

type beyond = { libraries : unit -> string list; run : library:string option -> Cli.t -> int option }

let beyond = ref { libraries = (fun () -> []); run = (fun ~library:_ _ -> None) }

let run_units ~library ~libraries ~promote (o : Cli.t) own =
  let chosen = List.filter (fun e -> Cli.named o e.case.name && Cli.from_file o e.case.file) own in
  if o.list then begin
    List.iter (fun e -> Printf.printf "unit  %s  %s\n" e.case.name (Runner.at e.case)) chosen;
    Some 0
  end
  else if chosen = [] then None
  else if Runner.work ~libraries (Array.of_list chosen) then exit 0
  else begin
    let passed, failed, changed, skipped, timings = Runner.run ~libraries o (Array.of_list chosen) in
    let written = changed = 0 || Golden.write_corrections () in
    Term.out ((if failed + changed > 0 then "\n" else "") ^ Runner.summary ~passed ~failed ~changed ~skipped ~unnamed:(List.length own - List.length chosen) timings);
    if libraries && List.compare_lengths chosen own = 0 then
      List.iter
        (fun dir -> Term.out (Printf.sprintf "  nobody runs the tests of %s: name it in this runner's (libraries), or give it (inline_tests)\n" dir))
        (Strays.find ~files:(List.map (fun e -> e.case.file) !registered));
    Report.write ~runner:(match library with Some l -> "unit-" ^ l | None -> "unit-" ^ program ());
    (* dune compares the .corrected file next, and that is what fails *)
    Some (if failed > 0 || (changed > 0 && not (written && (promote || Golden.updating ()))) then 1 else 0)
  end

let run_all ?library ?(libraries = false) ?(promote = false) ?options:o () =
  Sys_stubs.setenv "HUNT_RUNNING" "1";
  Sys_stubs.setenv "TZ" (Option.value (Env.get "HUNT_TZ") ~default:"UTC");
  Moment.start ();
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

(* whoever read the report has seen enough: dune test | head *)
let run ?library ?libraries ?promote ?options () =
  try run_all ?library ?libraries ?promote ?options () with Sys_error m when Text.contains m "Broken pipe" -> 141

let main ?libraries () = exit (run ?libraries ())
