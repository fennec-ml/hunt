(* One timer does for all tests: it is moved on as they go by, once a second at most. So it costs a fast test nothing, and only ever
   goes off in one that is over its limit: no other is disturbed in what it waits for, as each signal would do.

   OCaml hears of a signal at its next safe place, and each loop and each allocation has one. There the test gets an exception. One that
   catches it and goes on gets it again; one that never comes to such a place, for it waits in C for ever, ends the process a little
   later (hunt_unit_stubs.c). *)

(* what the environment says, read once for a run *)
let given = ref None
let longer = ref 1.

let read_settings () =
  let number name = Option.bind (Env.get name) float_of_string_opt in
  let more f = Float.max 1. (Option.value f ~default:1.) in
  given := Option.bind (number "HUNT_LIMIT_S") (fun s -> if s >= 0. then Some s else None);
  (* a property with ten thousand values has a hundred times as long as with the usual hundred *)
  longer := more (Slowness.given ()) *. more (Option.map (fun n -> n /. 100.) (number "HUNT_COUNT"))

let is_off () = !given = Some 0.

let limit = ref 0. (* of the test that runs, in seconds *)
let running = ref false (* the test's own code, and none of ours *)
let since = ref Budget_clock.never
let rang = ref false and what_was_said = ref ""
let said () = if !rang then !what_was_said else ""
let due = ref 0 (* when the timer goes off *)
let mark = ref ""
let heard = ref Budget_clock.never (* when another thread first heard of it *)

(* the innermost line of the project's own that the test was at, as far as the compiler has written it down: of a loop with nothing in it,
   it has not. Around it are [attempt], and [ring] with what that does *)
let place () =
  let is part slot = String.starts_with ~prefix:part (Option.value (Printexc.Slot.name slot) ~default:"") in
  let line slot =
    match Printexc.Slot.location slot with
    | Some l when (not (is "Hunt_unit" slot)) && Build.is_ours l.filename -> Some (Printf.sprintf ", at %s:%d" l.filename l.line_number)
    | _ -> None
  in
  let rec outwards = function
    | slot :: _ when is "Hunt_unit__Alarm.attempt" slot -> None
    | slot :: rest -> (match line slot with None -> outwards rest | at -> at)
    | [] -> None
  in
  match Printexc.backtrace_slots (Printexc.get_callstack 1000) with
  | Some slots -> Option.value (outwards (Array.to_list slots)) ~default:""
  | None -> ""

(* any thread may be the first to hear of a signal: it is for the test's own, unless that only waits for the others *)
let not_for_us now =
  (not (Sys_stubs.alarm_here ()))
  && begin
    if !heard == Budget_clock.never then heard := now;
    Budget_clock.ms !heard now < 100.
  end

(* most of its time, for a build that is nice has to wait for all others. Then it has that once more, and again, but not for ever *)
let waited_for_a_cpu now =
  let ms = !limit *. 1000. in
  Budget_clock.own_ms !since now < ms /. 2. && Budget_clock.ms !since now < 10. *. ms

let ring _ =
  if !running then
    let now = Budget_clock.read () in
    if not_for_us now then Sys_stubs.alarm_in 1
    else if (not !rang) && waited_for_a_cpu now then Sys_stubs.alarm_in (int_of_float (!limit *. 1000.))
    else begin
      if not !rang then begin
        what_was_said := Budget.still_running ~seconds:!limit (place ());
        Sys_stubs.alarm_heard !what_was_said;
        rang := true
      end;
      raise (Check.Endless !what_was_said)
    end

let during f =
  read_settings ();
  if is_off () then f ()
  else begin
    let before = Sys.signal Sys.sigalrm (Signal_handle ring) in
    mark := Term.mark ~ok:false;
    due := 0;
    Fun.protect ~finally:(fun () -> Sys_stubs.alarm_in 0; Sys.set_signal Sys.sigalrm before) f
  end

let start (case : Registry.case) began =
  let budget = if case.budget > 0. then case.budget else Budget.default_ms in
  limit := Budget.limit_s ?given:!given ~counts:Budget.counts ~library:case.library budget *. !longer;
  since := began;
  let since = Budget_clock.wall_ns began and ns = int_of_float (!limit *. 1e9) in
  let some = ns / 30 in
  if !due < since + ns || !due > since + ns + some then begin
    due := since + ns + some;
    (* a test may have set a handler of its own *)
    Sys.set_signal Sys.sigalrm (Signal_handle ring);
    Sys_stubs.alarm_in ((ns + some) / 1_000_000)
  end;
  rang := false;
  heard := Budget_clock.never;
  Sys_stubs.alarm_test ~mark:!mark ~name:case.name ~file:case.file ~line:case.line ~since;
  running := true

(* it is over with the last step of the body, within the match: whatever rings before that is caught here *)
let run body = match body (); running := false with () -> Ok () | exception e -> running := false; Error e

let attempt case ~since body =
  if is_off () then run body
  else begin
    start case since;
    let result = run body in
    Sys_stubs.alarm_over ();
    if not !rang then result
    else begin
      due := 0;
      match result with Error (Check.Endless _) -> result | _ -> Error (Check.Endless !what_was_said)
    end
  end
