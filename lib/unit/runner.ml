(* Runs inline tests: each measured, those of a long run shared among processes, and says what came of them. *)

open Registry

let budget_of { case; _ } =
  if not Budget.counts then infinity else if case.budget > 0. then case.budget else if case.library <> "" then Budget.default_ms else infinity
let at case = if case.file = "" then "" else Printf.sprintf "%s:%d" case.file case.line

let plural n what = Printf.sprintf "%d %s%s" n what (if n = 1 then "" else "s")

type outcome = Passed | Failed of string | Changed of string | Skipped of string

(* The tests of the files [next] hands out, each measured, and what came of them to [record]: at once, or for one over its
   budget after the others, when it has had a second run on its own. *)
let run_files ~libraries ?(stop = fun () -> false) ~next ~record files =
  Alarm.during @@ fun () ->
  Budget_clock.with_lock @@ fun lock ->
  let judge = function
    | Error (Golden.Mismatch _ as m) -> Changed (Check.describe m)
    | Error (Check.Skipped why) -> Skipped why
    | Error m -> Failed (Check.describe m)
    | Ok () -> Passed
  in
  (* That it holds, the first run has shown. The second is about its time, and may fail: a test can count on being the first, or on
     those before it. *)
  let judge_time e second ms ~slowness =
    let budget = budget_of e *. slowness in
    if ms <= budget then Passed
    else
      let twice, but = match second with Ok () -> (", twice", "") | Error m -> ("", "\nIt ran again, to be sure, and failed then: " ^ Check.describe m) in
      Failed (Printf.sprintf "over its time budget: %.1f ms > %.0f ms%s%s. Make it fast, or give it its own with a reason: \"... [budget <n>ms: <why>]\"%s" ms budget (Slowness.words_of_own_time slowness) twice but)
  in
  let again = Queue.create () and at_least = Slowness.of_any_test () in
  (* one test's closing reading is the next one's opening reading *)
  let mark = ref (Budget_clock.read ()) in
  let first (at, e) =
    if libraries then Build.enter_library e.case.file;
    if Budget_clock.first lock then mark := Budget_clock.read ();
    let start = !mark in
    let result = Alarm.attempt e.case ~since:start e.body in
    let over = Budget_clock.read () in
    let ms = Budget_clock.own_ms start over in
    Budget_clock.after_first lock over;
    mark := over;
    match result with
    | Ok () when ms > budget_of e *. at_least -> Queue.add (at, e, ms) again
    | _ -> if record at (judge result) ms then mark := Budget_clock.read ()
  in
  let second (at, e, before) =
    if libraries then Build.enter_library e.case.file;
    let result, ms, slowness =
      Budget_clock.alone lock (fun () ->
          (* a look before and one after: it may have run on a slower CPU than what follows it *)
          let slow = Slowness.glance () in
          let watch = Slots.watch () and start = Budget_clock.read () in
          let result = Alarm.attempt e.case ~since:start e.body in
          let over = Budget_clock.read () in
          let ms = Budget_clock.own_ms start over and computed = Budget_clock.cpu_ms start over in
          (* what it waits for, a process it started say, has to wait for a CPU itself: that is not the test's time *)
          let ms = if Result.is_error result then before else Float.min before (if ms > budget_of e && Slots.crowded watch then computed else ms) in
          (result, ms, if ms > budget_of e then Float.max slow (Slowness.of_own_time ~cpu_ms:computed) else 1.))
    in
    ignore (record at (judge_time e result ms ~slowness) ms)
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
let crowded = 0.6 (* the part of its time a worker may wait for a CPU before it leaves *)

(* Most runs are over before a second process has started. One that is not hands what is left to a queue and hires as time
   goes by: twice as many whenever it has taken twice as long, as far as there is room. *)
let share_out ~alone ~home files =
  let started = Budget_clock.read () and watch = Slots.watch () in
  let at = ref 0 and team = ref None and hired = ref 0 and hire_at = ref patience_ms in
  let hire t =
    hire_at := !hire_at *. 2.;
    match min (max 2 !hired) (Slots.room watch) with
    | 0 -> ()
    | n ->
      let here = Sys.getcwd () in
      Sys.chdir home;
      for _ = 1 to n do Workers.hire t; incr hired done;
      Sys.chdir here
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

let work ~libraries entries =
  Workers.work (fun ~next ~report ->
      match Slots.take () with
      | None -> ()
      | Some _ ->
        let watch = Slots.watch () and busy = ref false in
        let next () = if !busy then None else (busy := Slots.waiting watch > crowded; next ()) in
        run_files ~libraries ~next ~record:(fun at outcome ms -> report (Result (at, outcome, ms)); true) (by_file entries);
        List.iter (fun c -> report (Corrected c)) (Golden.corrected ()))

let run ~libraries (o : Cli.t) entries =
  let passed = ref 0 and failed = ref 0 and changed = ref 0 and skipped = ref [] and timings = ref [] in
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
    | Skipped why ->
      skipped := why :: !skipped;
      report (Skipped why);
      if o.verbose then Term.out (Printf.sprintf "  skip  %s: %s\n" c.name why)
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
    (match outcome with Failed _ | Changed _ -> failure := true | Passed | Skipped _ -> ());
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
  (!passed, !failed, !changed, List.rev !skipped, !timings)

let summary ~passed ~failed ~changed ~skipped ~unnamed timings =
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
    (if skipped = [] then [] else [ Report.skips skipped ])
    @ (if unnamed > 0 then [ Printf.sprintf "%d not asked for" unnamed ] else [])
    @ if slowest = [] then [] else [ "slowest " ^ String.concat ", " (List.map (fun (ms, n) -> Printf.sprintf "%s %.1fms" n ms) slowest) ]
  in
  Printf.sprintf "  %s%s\n" head (String.concat "" (List.map (fun n -> Term.paint Dim (" · " ^ n)) notes))
