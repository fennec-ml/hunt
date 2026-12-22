include Hunt_unit.Text
include Driver.Make (Cdp_backend)
module Diag = Backend.Diag

let tier = "browser"

(* ── the browsers of a run ──
   Started once, shared by all tests, gone at the run's end. There is always a page ready before a test asks for it, made
   (or cleaned up) while others run. *)

type lease = { page : Cdp_backend.t; give_back : clean:bool -> unit }
type running = { browser : Cdp.t; ready : (lease, exn) result Eio.Stream.t; mutable coming : int  (* ready, or about to be *) }
type fleet = { of_run : Eio.Switch.t; browsers : running Eio.Lazy.t array; mutable turn : int; mutable expected : int  (* tests still to come *) }

let fleet : fleet option ref = ref None

let the_fleet (w : Scenario.world) =
  match !fleet with
  | Some f when f.of_run == w.sw -> f
  | _ ->
    let start () = { browser = Chrome.launch ~sw:w.sw ~env:w.env ~headed:w.options.headed (); ready = Eio.Stream.create max_int; coming = 0 } in
    let browsers = Array.init (max 1 w.options.browsers) (fun _ -> Eio.Lazy.from_fun ~cancel:`Protect start) in
    let f = { of_run = w.sw; browsers; turn = 0; expected = 0 } in
    fleet := Some f;
    f

(* A fiber of the run owns a context, and offers one page after another from it for as long as it is fit for use. *)
let open_context (w : Scenario.world) fleet running =
  running.coming <- running.coming + 1;
  let headed = w.options.headed in
  let rec offer (page : Cdp_backend.t) =
    let over, give_back = Eio.Promise.create () in
    Eio.Stream.add running.ready (Ok { page; give_back = (fun ~clean -> Eio.Promise.resolve give_back clean) });
    let clean = Eio.Promise.await over in
    if clean && (not page.home.spoilt) && (not headed) && fleet.expected > running.coming then begin
      running.coming <- running.coming + 1;
      attempt (fun () -> Cdp_backend.renew page)
    end
    else try Cdp_backend.dispose page with Cdp.Protocol_error _ -> () (* no concern of a test any more *)
  and attempt page = match page () with page -> offer page | exception (Cdp.Protocol_error _ as e) -> Eio.Stream.add running.ready (Error e) in
  Eio.Fiber.fork_daemon ~sw:w.sw (fun () ->
      attempt (fun () -> Cdp_backend.create ~headed (Cdp_backend.Context.create running.browser));
      `Stop_daemon)

let with_page (w : Scenario.world) f =
  let fleet = the_fleet w in
  fleet.turn <- fleet.turn + 1;
  let running = Eio.Lazy.force fleet.browsers.(fleet.turn mod Array.length fleet.browsers) in
  if running.coming = 0 then open_context w fleet running;
  running.coming <- running.coming - 1;
  fleet.expected <- fleet.expected - 1;
  if running.coming = 0 && fleet.expected > 0 && not w.options.headed then open_context w fleet running;
  match Eio.Stream.take running.ready with
  | Error e -> raise e
  | Ok lease -> (
    match f lease.page with
    | outcome -> lease.give_back ~clean:(outcome = None); outcome
    | exception e -> lease.give_back ~clean:false; raise e)

(* before the first test, while its app starts *)
let warm (w : Scenario.world) tests =
  let fleet = the_fleet w in
  fleet.expected <- tests;
  match Eio.Lazy.force fleet.browsers.(1 mod Array.length fleet.browsers) with
  | running -> if running.coming = 0 then open_context w fleet running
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
