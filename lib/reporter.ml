module Term = Hunt_unit.Term
module Report = Hunt_unit.Report

type t = {
  emit : string -> unit;
  started : float;
  mutable passed : int;
  mutable failed : (string * string) list; (* name, how to run it again *)
  mutable manual : int;
  mutable skipped : string list; (* why *)
  mutable slow : (float * string) list; (* the slowest three *)
  mutable starts : float list; (* what each instance of an app took until it was ready, in ms *)
  mutable running : string list;
  mutable drawn : bool;
}

(* A scenario's lines. Where several run at once they are kept back and printed together. *)
type section = { r : t; kept : Buffer.t option }

let create ?(emit = Term.out) () =
  { emit; started = Hunt_unit.Moment.passed (); passed = 0; failed = []; manual = 0; skipped = []; slow = []; starts = []; running = []; drawn = false }

let clip n s = if String.length s <= n then s else String.sub s 0 (max 0 (n - 3)) ^ "..."

(* One string per write: the status line erased, the text, the status line again. Nothing in between yields, so
   concurrent scenarios cannot tear each other's lines. Cursor control goes to a terminal only. *)
let commit r text =
  let caps = Term.caps () in
  let erase = if r.drawn then "\r\027[2K" else "" in
  let status =
    if caps.status && r.running <> [] then
      Term.paint Dim
        (clip (caps.width - 1)
           (Printf.sprintf "  %d passed%s  %s" r.passed
              (match List.length r.failed with 0 -> "" | n -> Printf.sprintf ", %d failed" n)
              (String.concat ", " (List.rev r.running))))
    else ""
  in
  r.drawn <- status <> "";
  if erase ^ text ^ status <> "" then r.emit (erase ^ text ^ status)

let print s text = match s.kept with Some b -> Buffer.add_string b text | None -> commit s.r text

let section r ~together name f =
  let s = { r; kept = (if together then Some (Buffer.create 256) else None) } in
  r.running <- name :: r.running;
  commit r "";
  Fun.protect
    ~finally:(fun () ->
      r.running <- (let rec drop = function x :: rest when x = name -> rest | x :: rest -> x :: drop rest | [] -> [] in drop r.running);
      commit r (match s.kept with Some b -> Buffer.contents b | None -> ""))
    (fun () -> f s)

let heading s ?(note = "") text = print s (Printf.sprintf "\n%s%s\n" (Term.paint Bold text) (if note = "" then "" else "  " ^ Term.paint Dim note))
let note s text = print s (Term.indent (Term.paint Dim text))

let quote s = "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

(* the runner as dune keeps it: what ran may have been a copy in a sandbox, gone by now *)
let program () =
  let name = Filename.basename Sys.executable_name and folder = Filename.basename (Filename.dirname Sys.executable_name) in
  match Hunt_unit.Build.kept_dir () with
  | Some dir when Filename.check_suffix folder ".inline-tests" -> String.concat "/" [ dir; folder; name ]
  | Some dir when Filename.is_relative Sys.executable_name -> dir ^ "/" ^ name
  | _ -> Sys.executable_name

let rerun name = Printf.sprintf "%s --grep %s" (Option.value (Hunt_unit.Env.get "HUNT_RERUN") ~default:(program ())) (quote name)

let case s ~tier ?grep ~(case : Hunt_unit.case) ~ms outcome =
  let grep = Option.value grep ~default:case.name in
  Report.add { tier; name = case.name; file = case.file; line = case.line; ms; outcome };
  s.r.slow <- List.filteri (fun i _ -> i < 3) (List.sort (fun a b -> compare b a) ((ms, case.name) :: s.r.slow));
  let at = if case.file = "" then "" else Printf.sprintf "%s:%d" case.file case.line in
  match outcome with
  | Passed ->
    s.r.passed <- s.r.passed + 1;
    print s (Term.verdict_line ~ok:true case.name ms)
  | Skipped why ->
    s.r.skipped <- why :: s.r.skipped;
    print s (Printf.sprintf "  %s  %s %s\n" (Term.paint Dim (Term.glyph ~unicode:"○" ~ascii:"skip")) case.name (Term.paint Dim ("(" ^ why ^ ")")))
  | Failed detail ->
    s.r.failed <- (case.name, rerun grep) :: s.r.failed;
    print s (Term.verdict_line ~ok:false ~at case.name ms ^ Term.indent detail)

let manual r cases =
  List.iter
    (fun (tier, (c : Hunt_unit.case)) ->
      r.manual <- r.manual + 1;
      Report.add { tier; name = c.name; file = c.file; line = c.line; ms = 0.; outcome = Skipped "manual" })
    cases

let app_started r ~ms = r.starts <- ms :: r.starts
let failed r = r.failed <> []
let seconds ms = if ms < 1000. then Printf.sprintf "%.0f ms" ms else Printf.sprintf "%.1f s" (ms /. 1000.)

let finish r =
  let took = seconds ((Hunt_unit.Moment.passed () -. r.started) *. 1000.) in
  let slow = List.filter (fun (ms, _) -> ms >= 1000.) r.slow and starting = List.fold_left ( +. ) 0. r.starts in
  let notes =
    (if r.skipped = [] then [] else [ Report.skips (List.rev r.skipped) ])
    @ (if r.manual = 0 then [] else [ Printf.sprintf "%d manual, not run (--manual)" r.manual ])
    @ (if slow = [] then [] else [ "slowest " ^ String.concat ", " (List.map (fun (ms, name) -> name ^ " " ^ seconds ms) slow) ])
    @ match r.starts with
      | _ :: _ when starting >= 1000. ->
        let n = List.length r.starts in
        [ Printf.sprintf "the app started %s, %s each" (if n = 1 then "once" else Printf.sprintf "%d times" n) (seconds (starting /. float_of_int n)) ]
      | _ -> []
  in
  let notes = String.concat "" (List.map (fun n -> Term.paint Dim (" · " ^ n)) notes) in
  match List.rev r.failed with
  | [] -> commit r (Printf.sprintf "\n  %s%s\n" (Term.paint Green (Printf.sprintf "%d passed in %s" r.passed took)) notes)
  | failed ->
    let line (name, again) = Printf.sprintf "  %s  %s\n     %s\n" (Term.paint Red (Term.glyph ~unicode:"✗" ~ascii:"FAIL")) name (Term.paint Dim again) in
    commit r
      (Printf.sprintf "\n  %s%s\n%s"
         (Term.paint Red (Printf.sprintf "%d of %d failed in %s" (List.length failed) (List.length failed + r.passed) took))
         notes
         (String.concat "" (List.map line failed)))
