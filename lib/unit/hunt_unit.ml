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

type outcome = Passed | Failed of string | Changed of string

(* The tests of the files [next] hands out, each measured, and what came of them to [record]: at once, or for one over its
   budget after the others, when it has had a second run on its own. *)
let run_files ~libraries ?(stop = fun () -> false) ~next ~record files =
  Budget_clock.with_lock @@ fun lock ->
  let judge e result ms =
    match result with
    | Error (Golden.Mismatch _ as m) -> Changed (describe m)
    | Error m -> Failed (describe m)
    | Ok () when ms > budget_of e ->
      Failed (Printf.sprintf "over its time budget: %.1f ms > %.0f ms, twice. Make it fast, or give it its own with a reason: \"... [budget <n>ms: <why>]\"" ms (budget_of e))
    | Ok () -> Passed
  in
  let again = Queue.create () in
  (* one test's closing reading is the next one's opening reading *)
  let mark = ref (Budget_clock.read ()) in
  let first (at, e) =
    if libraries then Build.enter_library e.case.file;
    if Budget_clock.first lock then mark := Budget_clock.read ();
    let start = !mark in
    let result = attempt e.body in
    let over = Budget_clock.read () in
    let ms = Budget_clock.own_ms start over in
    Budget_clock.after_first lock over;
    mark := over;
    match result with
    | Ok () when ms > budget_of e -> Queue.add (at, e, ms) again
    | _ -> if record at (judge e result ms) ms then mark := Budget_clock.read ()
  in
  let second (at, e, before) =
    if libraries then Build.enter_library e.case.file;
    let result, ms =
      Budget_clock.alone lock (fun () ->
          let start = Budget_clock.read () in
          let result = attempt e.body in
          (result, Budget_clock.own_ms start (Budget_clock.read ())))
    in
    let ms = Float.min before ms in
    ignore (record at (judge e result ms) ms)
  in
  let unless_stopped f x = if not (stop ()) then f x in
  let rec go () = match next () with Some i -> List.iter (unless_stopped first) files.(i); go () | None -> () in
  go ();
  Queue.iter (unless_stopped second) again

(* Tests of one file stay together and in order, for they may count on each other. A queue holds only so many pieces of
   work: with more files than that, a piece is several. *)
let by_file entries =
  let add same pieces x = match pieces with (y :: _ as piece) :: rest when same x y -> (x :: piece) :: rest | _ -> [ x ] :: pieces in
  let gather same l = List.rev_map List.rev (List.fold_left (add same) [] l) in
  let files = gather (fun (_, e) (_, e') -> e.case.file = e'.case.file) (Array.to_list (Array.mapi (fun i e -> (i, e)) entries)) in
  let several = 1 + (List.length files / Workers.max_work) in
  List.mapi (fun i file -> (i / several, file)) files
  |> gather (fun (i, _) (i', _) -> i = i')
  |> List.map (List.concat_map snd)
  |> Array.of_list

(* what a worker says *)
type said = Result of int * outcome * float | Corrected of (string * (Source.span * string) list)

let patience_ms = 100. (* what a run may take before it is worth another process *)
let crowded = 0.3 (* the part of the time spent waiting for a CPU from which on more processes would only wait more *)

(* Most runs are over before a second process has started. One that is not hands what is left to a queue and hires as time
   goes by: twice as many whenever it has taken twice as long, as far as there are free slots and the machine keeps up. *)
let share_out ~alone ~home files =
  let started = Budget_clock.read () and watch = Slots.watch () in
  let at = ref 0 and team = ref None and hired = ref 0 and hire_at = ref patience_ms in
  let hire t =
    hire_at := !hire_at *. 2.;
    if Slots.waiting watch < crowded then begin
      let here = Sys.getcwd () in
      Sys.chdir home;
      for _ = 1 to min (max 2 !hired) (Slots.free ()) do Workers.hire t; incr hired done;
      Sys.chdir here
    end
  in
  let next () =
    let left = Array.length files - !at in
    let late = Budget_clock.ms started (Budget_clock.read ()) > !hire_at in
    if !team = None && late && left > 1 && (not alone) && Workers.can_have_some () then begin
      ignore (Slots.take () : Slots.t option); (* its own, now that it is one of several *)
      team := Some (Workers.start (List.init left (fun i -> !at + i)))
    end;
    match !team with
    | Some t -> if late then hire t; Workers.next t
    | None -> if left = 0 then None else (incr at; Some (!at - 1))
  in
  (next, team)

let run_worker ~libraries entries =
  Workers.work (fun ~next ~report ->
      match Slots.take () with
      | None -> ()
      | Some _ ->
        let watch = Slots.watch () and busy = ref false in
        let next () = if !busy then None else (busy := Slots.waiting watch > 2. *. crowded; next ()) in
        run_files ~libraries ~next ~record:(fun at outcome ms -> report (Result (at, outcome, ms)); true) (by_file entries);
        List.iter (fun c -> report (Corrected c)) (Golden.corrected ()))

let run_entries ~libraries (o : Cli.t) entries =
  let passed = ref 0 and failed = ref 0 and changed = ref 0 and timings = ref [] in
  let print e outcome ms =
    let c = e.case in
    timings := (ms, c.name) :: !timings;
    let report outcome = Report.add { tier = "unit"; name = c.name; file = c.file; line = c.line; ms; outcome } in
    let bad count detail =
      incr count;
      report (Failed detail);
      Term.out (Term.verdict_line ~ok:false ~at:(at c) c.name ms ^ Term.indent detail)
    in
    match outcome with
    | Failed detail -> bad failed detail
    | Changed detail -> bad changed detail
    | Passed ->
      incr passed;
      report Passed;
      if o.verbose then Term.out (Term.verdict_line ~ok:true ~at:(at c) c.name ms)
  in
  let home = Sys.getcwd () in
  let next, team = share_out ~alone:o.bail ~home (by_file entries) in
  let results = Array.make (Array.length entries) None in
  let shown = Array.make (Array.length entries) false in
  let show at = match results.(at) with Some (outcome, ms) when not shown.(at) -> shown.(at) <- true; print entries.(at) outcome ms | _ -> () in
  let failure = ref false in
  let record at outcome ms =
    results.(at) <- Some (outcome, ms);
    if outcome <> Passed then failure := true;
    (* alone it is said at once; in company, in order at the end *)
    !team = None && (show at; outcome <> Passed || o.verbose)
  in
  Fun.protect ~finally:(fun () -> if libraries then Sys.chdir home) (fun () ->
      run_files ~libraries ~stop:(fun () -> o.bail && !failure) ~next ~record (by_file entries));
  Option.iter
    (fun t ->
      let said, ended = Workers.finish t in
      List.iter (function Result (at, outcome, ms) -> results.(at) <- Some (outcome, ms) | Corrected c -> Golden.correct c) said;
      if ended <> [] then
        Array.iteri
          (fun at r -> if r = None then results.(at) <- Some (Failed ("the process that ran this file's tests ended with " ^ String.concat ", " ended), 0.))
          results;
      Array.iteri (fun at _ -> show at) entries)
    !team;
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
  else if run_worker ~libraries (Array.of_list chosen) then exit 0
  else begin
    let passed, failed, changed, timings = run_entries ~libraries o (Array.of_list chosen) in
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
