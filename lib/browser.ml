include Hunt_unit.Text
include Driver.Make (Cdp_backend)
module Diag = Backend.Diag

let tier = "browser"

(* ── the browsers of a run ──
   Started once, shared by all tests, gone at the run's end. A new page is a new process of the browser's, and most of a
   short test's time would be waiting for it; so the next test's page is made while this one runs. *)

type lease = { page : Cdp_backend.t; give_back : unit -> unit }
type running = { chrome : Chrome.t; control : Cdp.t; mutable ready : (lease, exn) result Eio.Promise.t option }
type fleet = { of_run : Eio.Switch.t; browsers : running Eio.Lazy.t array; mutable turn : int; mutable expected : int  (* tests still to come *) }

let fleet : fleet option ref = ref None

let the_fleet (w : Scenario.world) =
  match !fleet with
  | Some f when f.of_run == w.sw -> f
  | _ ->
    let start () =
      let chrome = Chrome.launch ~sw:w.sw ~env:w.env ~headed:w.options.headed () in
      { chrome; control = Chrome.connect ~sw:w.sw chrome; ready = None }
    in
    let browsers = Array.init (max 1 w.options.browsers) (fun _ -> Eio.Lazy.from_fun ~cancel:`Protect start) in
    let f = { of_run = w.sw; browsers; turn = 0; expected = 0 } in
    fleet := Some f;
    f

(* A fiber of the run owns the page, not the test: it cleans up after the test without the next one waiting for it. *)
let open_page (w : Scenario.world) running =
  let opened, resolve = Eio.Promise.create () in
  Eio.Fiber.fork_daemon ~sw:w.sw (fun () ->
      (try
         Eio.Switch.run (fun sw ->
             let page = Cdp_backend.create ~sw ~browser:running.control ~chrome:running.chrome in
             let over, give_back = Eio.Promise.create () in
             Eio.Promise.resolve resolve (Ok { page; give_back = Eio.Promise.resolve give_back });
             Eio.Promise.await over;
             (* a page that is broken by now is no concern of the next test *)
             try Cdp_backend.dispose page with Cdp.Protocol_error _ -> ())
       with
       | Eio.Cancel.Cancelled _ as e -> raise e
       | e -> ignore (Eio.Promise.try_resolve resolve (Error e)));
      `Stop_daemon);
  opened

let prepare w running = if running.ready = None && not w.Scenario.options.headed then running.ready <- Some (open_page w running)

let with_page (w : Scenario.world) f =
  let fleet = the_fleet w in
  fleet.turn <- fleet.turn + 1;
  fleet.expected <- fleet.expected - 1;
  let running = Eio.Lazy.force fleet.browsers.(fleet.turn mod Array.length fleet.browsers) in
  let opened = match running.ready with Some p -> running.ready <- None; p | None -> open_page w running in
  match Eio.Promise.await opened with
  | Error e -> raise e
  | Ok lease ->
    if fleet.expected > 0 then prepare w running;
    Fun.protect ~finally:lease.give_back (fun () -> f lease.page)

(* before the first test, while its app starts *)
let warm (w : Scenario.world) tests =
  let fleet = the_fleet w in
  fleet.expected <- tests;
  match Eio.Lazy.force fleet.browsers.(1 mod Array.length fleet.browsers) with
  | running -> prepare w running
  | exception (Chrome.No_browser _ | Cdp.Protocol_error _) -> () (* the first test will say it *)

let save_screenshot dir name png =
  let safe = String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_') as c -> c | _ -> '_') name in
  let path = Filename.concat dir (safe ^ ".png") in
  match Hunt_unit.Build.write path png with () -> Some path | exception Sys_error _ -> None

(* one try, on a page of its own *)
let attempt (w : Scenario.world) (case : Hunt_unit.case) (app : App.instance option) body : Failure.t option =
  with_page w @@ fun backend ->
  let clock = Eio.Stdenv.clock w.env in
  let base_url, endpoints = match app with Some a -> (Url.origin a.url ^ a.url.path, a.endpoints) | None -> ("", []) in
  let page =
    page ~backend ~now:(fun () -> Eio.Time.now clock) ~base_url ~endpoints
      ~timeout:(Option.value w.options.timeout ~default:5.) ()
  in
  let failed kind =
    let screenshot = Option.bind w.options.screenshots (fun dir -> Option.bind (Cdp_backend.screenshot backend) (save_screenshot dir case.name)) in
    Some { Failure.trace = trace page; kind; screenshot }
  in
  match Scenario.limited w case ~default:30. (fun () -> body page) with
  | () -> None
  | exception Step_failed -> failed Assertion
  | exception Scenario.Too_long s -> failed (Timed_out s)
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e -> failed (Errored (Scenario.explain e))

let register ?app (case : Hunt_unit.case) body =
  Scenario.add ~tier ~warm ?app case (fun w app section ->
      let started = Unix.gettimeofday () in
      let rec tries left = match attempt w case app body with Some _ when left > 0 -> tries (left - 1) | outcome -> outcome in
      let report outcome = Reporter.case section ~tier ~case ~ms:((Unix.gettimeofday () -. started) *. 1000.) outcome in
      match tries w.options.retries with
      | None -> report Passed
      | Some failure -> report (Failed (Failure.render ~color:(Hunt_unit.Term.caps ()).color failure))
      | exception (Chrome.No_browser m | Cdp.Protocol_error m) -> report (Failed m))

let test ?app name body = register ?app (Scenario.by_hand name) (fun page -> body page)

module Ppx = struct
  let test case body = register case body
end
