module Cli = Hunt_unit.Cli
module Slots = Hunt_unit.Slots

(* The scenarios of a file may count on each other, and those that share an app share its state: they run one after another, in
   order. An app of its own per file, or none at all, is what lets files run side by side. *)
type group = { app : App.t option; members : Scenario.t list }

let app_of ~app (s : Scenario.t) =
  if not s.needs_app then None else match s.app with Some _ as own -> own | None -> app

let split ~app scenarios =
  let started, shared = List.partition (fun s -> match app_of ~app s with Some a -> App.is_started a | None -> not s.Scenario.needs_app) scenarios in
  let key (s : Scenario.t) = ((s.case.file, s.needs_app), s.app) in
  let groups =
    List.fold_left
      (fun groups s ->
        match List.partition (fun (k, _) -> fst k = fst (key s) && snd k == snd (key s)) groups with
        | [ (k, members) ], rest -> (k, s :: members) :: rest
        | _ -> (key s, [ s ]) :: groups)
      [] started
    |> List.rev_map (fun (_, members) -> { app = app_of ~app (List.hd members); members = List.rev members })
  in
  (groups, List.map (fun s -> { app = app_of ~app s; members = [ s ] }) shared)

let run_group (w : Scenario.world) reporter ~together { app; members } =
  let each instance =
    List.iter
      (fun (s : Scenario.t) ->
        if not (w.options.bail && Reporter.failed reporter) then
          Reporter.section reporter ~together s.case.name (fun section -> s.run w instance section))
      members
  in
  if w.options.bail && Reporter.failed reporter then ()
  else
    match app with
    | None -> each None
    | Some app -> (
      let from = Hunt_unit.Moment.passed () in
      let ready instance =
        if App.is_started app then Reporter.app_started reporter ~ms:((Hunt_unit.Moment.passed () -. from) *. 1000.);
        each (Some instance)
      in
      let without (s : Scenario.t) outcome =
        Reporter.section reporter ~together s.case.name (fun section -> Reporter.case section ~tier:s.tier ~case:s.case ~ms:0. outcome)
      in
      try App.with_instance app ready with
      | Hunt_unit.Skipped why -> List.iter (fun s -> without s (Skipped why)) members
      | (Failure _ | Unix.Unix_error _ | Sys_error _) as e ->
        let rest = match List.length members - 1 with 0 -> "" | n -> Printf.sprintf "\nso %d more of this file did not run" n in
        without (List.hd members) (Failed (Hunt_unit.describe e ^ rest)))

let warm (w : Scenario.world) scenarios =
  List.sort_uniq compare (List.map (fun (s : Scenario.t) -> s.tier) scenarios)
  |> List.iter (fun tier ->
         let own = List.filter (fun (s : Scenario.t) -> s.tier = tier) scenarios in
         Option.iter
           (fun warm -> Eio.Fiber.fork_daemon ~sw:w.sw (fun () -> warm w (List.length own); `Stop_daemon))
           (List.hd own).warm)

(* One after another, and others beside it: as many as there is room for on the machine, asked again and again, since what
   the first ones need shows only once they run. When there is no room at all, one of them stops. *)
let as_there_is_room run groups =
  let queue = Queue.of_seq (List.to_seq groups) in
  let watch = Slots.watch () and others = ref 0 and one_less = ref false in
  let rec work ~leave = if not (Queue.is_empty queue || leave ()) then (run (Queue.take queue); work ~leave) in
  let leave () = !one_less && !others > 1 && (one_less := false; true) in
  Eio.Switch.run @@ fun sw ->
  let join slot =
    incr others;
    Eio.Fiber.fork ~sw (fun () -> Fun.protect ~finally:(fun () -> decr others; Slots.give slot) (fun () -> work ~leave))
  in
  let rec look most =
    let room = Slots.room watch in
    one_less := room = 0;
    for _ = 1 to min (min most room) (Queue.length queue - 1) do Option.iter join (Slots.take ()) done;
    if not (Queue.is_empty queue) then (Ambient.sleep 0.25; look 2)
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> look (max 1 (Domain.recommended_domain_count () / 2)); `Stop_daemon);
  work ~leave:(fun () -> false)

let run_all w reporter ~app scenarios =
  warm w scenarios;
  let alone, shared = split ~app scenarios in
  let run ~together = run_group w reporter ~together in
  match w.options.jobs with
  | Some jobs ->
    let at_once jobs groups = Eio.Fiber.List.iter ~max_fibers:jobs (run ~together:(min jobs (List.length groups) > 1)) groups in
    at_once jobs alone;
    at_once jobs shared
  | None ->
    as_there_is_room (run ~together:(List.compare_length_with alone 1 > 0)) alone;
    List.iter (run ~together:false) shared

let default_app : App.t option ref = ref None
let app a = default_app := Some a

(* a library's runner has the scenarios of that library; a program, all it links *)
let own ~library = List.filter (fun (s : Scenario.t) -> library = None || s.case.library = "" || Some s.case.library = library) (Scenario.all ())

let run_scenarios ~library (options : Cli.t) =
  let named = List.filter (fun (s : Scenario.t) -> Cli.from_file options s.case.file && Cli.named options s.case.name) (own ~library) in
  if named = [] then None
  else if options.list then begin
    List.iter (fun (s : Scenario.t) -> Printf.printf "%s  %s  %s:%d%s\n" s.tier s.case.name s.case.file s.case.line (if s.manual then "  (manual)" else "")) named;
    Some 0
  end
  else begin
    let chosen, manual = List.partition (fun (s : Scenario.t) -> options.manual || not s.manual) named in
    let app = match App.from_environment () with Some given -> Some given | None -> !default_app in
    let reporter = Reporter.create () in
    Ambient.run (fun env ->
        Eio.Switch.run (fun sw ->
            Reporter.manual reporter (List.map (fun (s : Scenario.t) -> (s.tier, s.case)) manual);
            run_all { Scenario.env; sw; options } reporter ~app chosen));
    Reporter.finish reporter;
    Hunt_unit.Report.write ~runner:(Option.value library ~default:(Filename.remove_extension (Filename.basename Sys.executable_name)));
    Some (if Reporter.failed reporter then 1 else 0)
  end

let () =
  Hunt_unit.beyond :=
    { libraries = (fun () -> List.sort_uniq compare (List.map (fun (s : Scenario.t) -> s.case.library) (Scenario.all ()))); run = run_scenarios }

let run ?app:a ?libraries () = Option.iter app a; Hunt_unit.run ?libraries ()
let main ?app ?libraries () = exit (run ?app ?libraries ())
