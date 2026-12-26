include Hunt_unit.Text
include Driver.Make (Cdp_backend)
module Diag = Backend.Diag

let tier = "browser"

(* ── the browser of a run ──
   Started once, shared by all tests, gone at the run's end. There is always a page ready before a test asks for it, made
   (or cleaned up) while others run. *)

type lease = { page : Cdp_backend.t; give_back : clean:bool -> unit }

type running = {
  of_run : Eio.Switch.t;
  browser : Cdp.t Eio.Lazy.t;
  ready : (lease, exn) result Eio.Stream.t;
  mutable coming : int;  (* pages ready, or about to be *)
  mutable expected : int;  (* tests still to come *)
}

let running : running option ref = ref None

let of_run (w : Scenario.world) =
  match !running with
  | Some r when r.of_run == w.sw -> r
  | _ ->
    let browser = Eio.Lazy.from_fun ~cancel:`Protect (fun () ->
        let b = Chrome.launch ~sw:w.sw ~env:w.env ~headed:w.options.headed ~internet:(!App.elsewhere || Hunt_unit.Env.on "HUNT_INTERNET") () in
        Cdp_backend.Context.watch b;
        b)
    in
    let r = { of_run = w.sw; browser; ready = Eio.Stream.create max_int; coming = 0; expected = 0 } in
    running := Some r;
    r

(* A fiber of the run owns a context, and offers one page after another from it for as long as it is fit for use. *)
let open_context (w : Scenario.world) running =
  let browser = Eio.Lazy.force running.browser in
  running.coming <- running.coming + 1;
  let headed = w.options.headed in
  let rec offer (page : Cdp_backend.t) =
    let over, give_back = Eio.Promise.create () in
    Eio.Stream.add running.ready (Ok { page; give_back = (fun ~clean -> Eio.Promise.resolve give_back clean) });
    let clean = Eio.Promise.await over in
    if clean && (not page.home.spoilt) && (not headed) && running.expected > running.coming then begin
      running.coming <- running.coming + 1;
      attempt (fun () -> Cdp_backend.renew page)
    end
    else try Cdp_backend.dispose page with Cdp.Protocol_error _ -> () (* no concern of a test any more *)
  and attempt page = match page () with page -> offer page | exception (Cdp.Protocol_error _ as e) -> Eio.Stream.add running.ready (Error e) in
  Eio.Fiber.fork_daemon ~sw:w.sw (fun () ->
      attempt (fun () -> Cdp_backend.create ~headed (Cdp_backend.Context.create browser));
      `Stop_daemon)

(* a page in a window: a context and a page for this test alone, with nothing hidden about it *)
let with_window running f =
  let page = Cdp_backend.create ~headed:true (Cdp_backend.Context.create (Eio.Lazy.force running.browser)) in
  Fun.protect ~finally:(fun () -> try Cdp_backend.dispose page with Cdp.Protocol_error _ -> ()) (fun () -> f page)

let with_ready_page (w : Scenario.world) running f =
  if running.coming = 0 then open_context w running;
  running.coming <- running.coming - 1;
  if running.coming = 0 && running.expected > 0 && not w.options.headed then open_context w running;
  match Eio.Stream.take running.ready with
  | Error e -> raise e
  | Ok lease -> (
    match f lease.page with
    | outcome -> lease.give_back ~clean:(outcome = None); outcome
    | exception e -> lease.give_back ~clean:false; raise e)

let with_page (w : Scenario.world) ~window f =
  let running = of_run w in
  running.expected <- running.expected - 1;
  if window then with_window running f else with_ready_page w running f

(* before the first test, while its app starts *)
let warm (w : Scenario.world) tests =
  let running = of_run w in
  running.expected <- tests;
  try if running.coming = 0 then open_context w running
  with Chrome.No_browser _ | Cdp.Protocol_error _ -> () (* the first test will say it *)

(* what every page starts with *)
let start : (page -> page) ref = ref Fun.id
let always steps = let before = !start in start := fun page -> steps (before page)

let may_lack = ref false
let optional () = may_lack := true

(* one try, on a page of its own *)
let attempt (w : Scenario.world) (case : Hunt_unit.case) (app : App.instance option) body : Failure.t option =
  with_page w ~window:(Hunt_unit.contains case.name "[window]") @@ fun backend ->
  let base_url, endpoints = match app with Some a -> (Url.origin (App.url a) ^ (App.url a).path, App.endpoints a) | None -> ("", []) in
  let trace = ref [] in
  let app_clock = Option.bind app (fun a -> Option.map (fun _ -> { Backend.ahead = (fun () -> Option.get (App.moved a)); advance = App.advance a }) (App.moved a)) in
  let page () =
    page ~trace ~backend ~now:Hunt_unit.Moment.passed ~base_url ~endpoints ?pictures:w.options.screenshots ~prepare:!start ?app_clock
      ~timeout:(Option.value w.options.timeout ~default:5.) ()
  in
  let failed kind =
    let screenshot = Option.bind w.options.screenshots (fun dir -> Option.bind (Cdp_backend.screenshot backend) (fun png -> Result.to_option (Picture.save ~dir ~name:case.name png))) in
    Some { Failure.trace = List.rev !trace; kind; screenshot }
  in
  match Scenario.limited case ~default:30. (fun () -> Http.beside w app (fun () -> body (page ()))) with
  | () -> None
  | exception Step_failed -> failed Assertion
  | exception Scenario.Too_long { seconds; slow } -> failed (Timed_out { seconds; slow })
  | exception ((Eio.Cancel.Cancelled _ | Hunt_unit.Skipped _) as e) -> raise e
  | exception e -> failed (Errored (Scenario.explain e))

let register ?app (case : Hunt_unit.case) body =
  Scenario.add ~tier ~warm ?app case (fun w app section ->
      let started = Hunt_unit.Moment.passed () in
      let rec tries left = match attempt w case app body with Some _ when left > 0 -> tries (left - 1) | outcome -> outcome in
      let report outcome = Reporter.case section ~tier ~case ~ms:((Hunt_unit.Moment.passed () -. started) *. 1000.) outcome in
      match tries w.options.retries with
      | None -> report Passed
      | Some failure -> report (Failed (Failure.render ~color:(Hunt_unit.Term.caps ()).color failure))
      | exception Hunt_unit.Skipped why -> report (Skipped why)
      | exception Chrome.No_browser why when !may_lack && Chrome.absent () -> report (Skipped why)
      | exception (Chrome.No_browser m | Cdp.Protocol_error m) -> report (Failed m))

let test ?app name body = register ?app (Hunt_unit.by_hand name) (fun page -> body page)

module Ppx = struct
  let test case body = register case body
end
