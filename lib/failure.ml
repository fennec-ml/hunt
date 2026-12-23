module Cond = Backend.Cond
module Diag = Backend.Diag

(* a step in the executed pipeline; the failed (or in-flight) one is the last *)
type step_status =
  | Ok                                  (* completed *)
  | Failed of Cond.t option * Diag.t    (* an assertion/action timed out, with its diagnostic *)
  | Running                             (* in flight when the test errored / timed out *)

(* [notes] are what happened meanwhile that the test did not do: a dialog, another element that matches too *)
type step = { index : int; label : string; status : step_status; ms : float; notes : string list }

type kind =
  | Assertion          (* a step's condition failed (the last step is [Failed _]) *)
  | Errored of string  (* the body raised a non-assertion exception *)
  | Timed_out of { seconds : float; slow : string } (* the test exceeded its budget; what to say of a slow machine *)

type t = {
  trace : step list;         (* executed steps, in order *)
  kind : kind;
  screenshot : string option;(* path to a PNG captured at the moment of failure, if enabled *)
}

(* ---------------------------------------------------------------- small helpers ---- *)
let line b s = Buffer.add_string b s; Buffer.add_char b '\n'
let truncate n s = if String.length s <= n then s else String.sub s 0 (max 0 (n - 1)) ^ "..."
let width s = String.fold_left (fun n c -> if Char.code c land 0xC0 = 0x80 then n else n + 1) 0 s
let pad_right n s = s ^ String.make (max 0 (n - width s)) ' '
let pad_left n s = String.make (max 0 (n - width s)) ' ' ^ s
let oneline s = String.map (fun c -> if c = '\n' || c = '\t' || c = '\r' then ' ' else c) s
let q s = "\"" ^ s ^ "\""

(* longest common prefix length — for pointing a caret at the first divergence *)
let common_prefix a b =
  let n = min (String.length a) (String.length b) in
  let rec go i = if i < n && a.[i] = b.[i] then go (i + 1) else i in
  go 0

(* A palette of styling functions. [plain] is all-identity (so colourless output is
   byte-for-byte what it always was); [ansi] wraps tokens in SGR codes. The renderer only
   ever colours a handful of well-delimited tokens, never whole lines, so alignment and the
   divergence caret are computed on the raw (uncoloured) text and stay correct. *)
type palette = {
  bad : string -> string;     (* failures / actual values / errors — red *)
  warn : string -> string;    (* timeouts / in-flight — yellow *)
  good : string -> string;    (* expected values / matched parts — green *)
  ok : string -> string;      (* the 'ok' status of a passed step — dim green *)
  sect : string -> string;    (* section headers — bold cyan *)
}

let plain = let id s = s in { bad = id; warn = id; good = id; ok = id; sect = id }
let sgr code s = "\027[" ^ code ^ "m" ^ s ^ "\027[0m"
let ansi =
  { bad = sgr "1;31"; warn = sgr "1;33"; good = sgr "32"; ok = sgr "2;32";
    sect = sgr "1;36" }

(* ---------------------------------------------------------------- sections --------- *)

(* the executed pipeline, numbered, the failed/running step marked with ">" *)
let render_trace b ~c trace =
  if trace = [] then ()
  else begin
    let stopped = List.length trace in
    line b ("  " ^ c.sect (Printf.sprintf "pipeline  (stopped at step %d of %d)" stopped stopped));
    let labelw = List.fold_left (fun w s -> max w (String.length s.label)) 0 trace |> min 56 in
    let idxw = String.length (string_of_int stopped) in
    List.iter
      (fun s ->
        let marker = match s.status with Ok -> " " | _ -> c.bad ">" in
        let status =
          let st = pad_right 4 (match s.status with Ok -> "ok" | Failed _ -> "FAIL" | Running -> "..") in
          match s.status with Ok -> c.ok st | Failed _ -> c.bad st | Running -> c.warn st
        in
        let ms = match s.status with Running -> "" | _ -> Printf.sprintf "%.0fms" s.ms in
        line b
          (Printf.sprintf "    %s %s  %s  %s  %s" marker (pad_left idxw (string_of_int s.index))
             (pad_right labelw (truncate labelw s.label)) status ms);
        List.iter (fun n -> line b (Printf.sprintf "      %s  · %s" (pad_left idxw "") n)) s.notes)
      trace;
    Buffer.add_char b '\n'
  end

(* an "expected vs actual" comparison with an optional divergence caret under the actual *)
let render_compare b ~c ~l1 ~v1 ~l2 ~v2 =
  let lw = max (String.length l1) (String.length l2) in
  let value_col = 6 + lw + 5 in (* "      " indent + padded label + "  :  " separator *)
  let cp = common_prefix v1 v2 in (* computed on the RAW values, before any colouring *)
  line b (Printf.sprintf "      %s  :  %s" (pad_right lw l1) (c.good v1));
  line b (Printf.sprintf "      %s  :  %s" (pad_right lw l2) (c.bad v2));
  if v1 <> v2 && cp > 0 && cp < String.length v2 then
    line b (c.bad (String.make (value_col + cp) ' ' ^ "^ first difference here"))

(* the per-reason "what happened" + the captured surrounding content *)
let render_what b ~c (cond : Cond.t option) (d : Diag.t) =
  let sel = match d.Diag.selector with Some s -> q s | None -> "(selector)" in
  let outer () = match d.Diag.outer_html with Some h -> line b ("      element:  " ^ h) | None -> () in
  let probe () =
    match d.Diag.probe with
    | [] | [ _ ] -> ()
    | parts ->
      line b "      selector probe (which part stops matching):";
      List.iter
        (fun (pfx, ok) -> line b (Printf.sprintf "        %s  %s" (if ok then c.ok "match   " else c.bad "NO MATCH") pfx))
        parts
  in
  let render_compare = render_compare ~c in
  line b ("  " ^ c.sect "what happened");
  (match d.Diag.reason with
   | Diag.No_match nearest ->
     line b (Printf.sprintf "      no element matches  %s" sel);
     if nearest <> "" then line b ("      " ^ nearest);
     probe ()
   | Diag.In_frame s ->
     line b (Printf.sprintf "      no element of the page itself matches  %s" sel);
     line b (Printf.sprintf "      in a frame there is one:  %s" (q s))
   | Diag.Bad_selector m -> line b (Printf.sprintf "      %s is not a selector:  %s" sel m)
   | Diag.Hidden_display v ->
     line b (Printf.sprintf "      %s is present but not shown — display:%s" sel v); outer ()
   | Diag.Hidden_visibility v ->
     line b (Printf.sprintf "      %s is present but not shown — visibility:%s" sel v); outer ()
   | Diag.Hidden_opacity ->
     line b (Printf.sprintf "      %s is present but invisible — opacity:0 (often a fade still in progress)" sel); outer ()
   | Diag.Zero_size ->
     line b (Printf.sprintf "      %s is present but has a zero-size box (no width or no height)" sel); outer ()
   | Diag.Disabled ->
     line b (Printf.sprintf "      %s is visible but [disabled] — it cannot be interacted with" sel); outer ()
   | Diag.Still_enabled -> line b (Printf.sprintf "      expected %s to be disabled, but it can be used" sel); outer ()
   | Diag.Moving -> line b (Printf.sprintf "      %s has not come to rest: an animation still moves it" sel); outer ()
   | Diag.Out_of_view -> line b (Printf.sprintf "      %s is outside the window; one would have to scroll to it" sel); outer ()
   | Diag.Not_focused other ->
     line b (Printf.sprintf "      %s does not have the focus; %s" sel (if other = "" then "nothing has" else other ^ " has it"));
     outer ()
   | Diag.Refused why -> line b (Printf.sprintf "      %s does not take this:  %s" sel why); outer ()
   | Diag.Nothing_came what -> line b ("      " ^ what)
   | Diag.Covered c ->
     line b (Printf.sprintf "      %s is visible but covered at its centre by  %s" sel c);
     line b "      a click would land on that element instead";
     outer ()
   | Diag.Not_hit_testable ->
     line b (Printf.sprintf "      %s is visible but nothing is hit-testable at its centre (off-screen?)" sel); outer ()
   | Diag.Still_visible ->
     line b (Printf.sprintf "      expected %s to be hidden, but it is still visible" sel); outer ()
   | Diag.Still_present n ->
     line b (Printf.sprintf "      expected %s to be removed, but %d still match" sel n)
   | Diag.Wrong_count n ->
     let want = match cond with Some (Cond.Count (_, m)) -> string_of_int m | _ -> "?" in
     line b (Printf.sprintf "      wanted %s to match %s element(s); found %d" sel want n)
   | Diag.Text_mismatch actual ->
     let l1, want, what = match cond with
       | Some (Cond.Text (_, s)) -> ("expected to contain", s, "its text does not contain the expected string")
       | Some (Cond.Text_is (_, s)) -> ("expected text", s, "its text is not the expected one")
       | Some (Cond.Text_not (_, s)) -> ("not expected", s, "its text has what should not be there")
       | _ -> ("expected", "?", "its text is another")
     in
     line b (Printf.sprintf "      %s exists, but %s" sel what);
     render_compare b ~l1 ~v1:want ~l2:"actual text" ~v2:(truncate 120 (oneline actual));
     Option.iter (fun n -> line b (Printf.sprintf "      %d elements match and this is the first; number %d has the text" d.Diag.matched n)) d.Diag.other;
     outer ()
   | Diag.Texts_mismatch actual ->
     let want = match cond with Some (Cond.Texts (_, l)) -> l | _ -> [] in
     line b (Printf.sprintf "      the texts of %s, in order:" sel);
     let rec rows i = function
       | [], [] -> ()
       | w, a ->
         let head = function [] -> None | x :: _ -> Some x and tail = function [] -> [] | _ :: l -> l in
         let shown = function Some s -> q (truncate 60 (oneline s)) | None -> "nothing" in
         (match head w, head a with
          | Some x, Some y when x = y -> line b (Printf.sprintf "        %d  %s" i (c.good (q x)))
          | x, y -> line b (Printf.sprintf "        %d  expected %s, got %s" i (c.good (shown x)) (c.bad (shown y))));
         rows (i + 1) (tail w, tail a)
     in
     rows 1 (want, actual)
   | Diag.Style_mismatch actual ->
     let name, want = match cond with Some (Cond.Style (_, n, v)) -> (n, v) | _ -> ("?", "?") in
     line b (Printf.sprintf "      %s exists, but its %s is another" sel name);
     render_compare b ~l1:"expected" ~v1:want ~l2:"actual" ~v2:actual;
     outer ()
   | Diag.Value_mismatch actual ->
     let want = match cond with Some (Cond.Value (_, s)) -> s | _ -> "?" in
     let av = match actual with Some s -> s | None -> "(no value property)" in
     line b (Printf.sprintf "      %s exists, but its value is not what was expected" sel);
     render_compare b ~l1:"expected value" ~v1:want ~l2:"actual value" ~v2:(truncate 120 av);
     outer ()
   | Diag.Checked_mismatch actual ->
     let want = match cond with Some (Cond.Checked (_, b)) -> b | _ -> not actual in
     line b (Printf.sprintf "      %s exists, but its checked state is not what was expected" sel);
     render_compare b ~l1:"expected checked" ~v1:(string_of_bool want) ~l2:"actual checked" ~v2:(string_of_bool actual);
     outer ()
   | Diag.Attr_absent ->
     let name, want = match cond with Some (Cond.Attr (_, n, v)) -> (n, v) | _ -> ("?", "?") in
     line b (Printf.sprintf "      %s exists, but has no [%s] attribute (expected %s)" sel name (q want)); outer ()
   | Diag.No_option (want, options) ->
     line b (Printf.sprintf "      %s has no option %s — by value or by label" sel (q want));
     line b (Printf.sprintf "      its options:  %s" (String.concat " · " options));
     outer ()
   | Diag.Attr_mismatch actual ->
     let name, want = match cond with Some (Cond.Attr (_, n, v)) -> (n, v) | _ -> ("?", "?") in
     line b (Printf.sprintf "      %s exists, but its [%s] attribute is wrong" sel name);
     render_compare b ~l1:"expected" ~v1:want ~l2:"actual" ~v2:(truncate 120 actual);
     outer ()
   | Diag.Url_mismatch actual ->
     let l1, want = match cond with Some (Cond.Url s) -> ("expected to contain", s) | Some (Cond.Url_is s) -> ("expected url", s) | _ -> ("expected", "?") in
     line b "      the URL is not the expected one";
     render_compare b ~l1 ~v1:want ~l2:"actual url" ~v2:actual
   | Diag.Too_wide what -> List.iter (fun l -> line b ("      " ^ l)) (String.split_on_char '\n' what)
   | Diag.Js_false ->
     let e = match cond with Some (Cond.Js e) -> e | _ -> "(predicate)" in
     line b (Printf.sprintf "      the JS predicate stayed false:  %s" (truncate 100 e))
   | Diag.Js_threw err ->
     let e = match cond with Some (Cond.Js e) -> e | _ -> "(predicate)" in
     line b (Printf.sprintf "      the JS predicate threw:  %s" (truncate 100 e));
     line b (Printf.sprintf "        error:  %s" (truncate 160 (oneline err)))
   | Diag.Nav_error e -> line b (Printf.sprintf "      navigation failed:  %s" e)
   | Diag.Nav_timeout -> line b "      navigation did not reach its 'load' event in time"
   | Diag.Backend_error m -> line b (Printf.sprintf "      a browser/protocol error occurred:  %s" (truncate 160 (oneline m)))
   | Diag.Logged -> line b "      the page logged errors or warnings, or could not load something (below)"
   | Diag.Picture m -> List.iter (fun l -> line b ("      " ^ l)) (String.split_on_char '\n' m)
   | Diag.Unknown s -> line b (Printf.sprintf "      %s" (if s = "" then "the condition was not met" else s)));
  Buffer.add_char b '\n'

(* url, readyState, and the captured console — console errors are high-signal *)
let render_page b ~c (d : Diag.t) =
  if d.Diag.url = "" && d.Diag.logs = [] then ()
  else begin
    line b ("  " ^ c.sect "page");
    if d.Diag.url <> "" then line b (Printf.sprintf "      url        %s   (readyState: %s)" d.Diag.url d.Diag.ready);
    (match d.Diag.logs with
     | [] -> line b "      console    (no messages)"
     | logs ->
       line b "      console    the page logged the following (often the real cause):";
       List.iter (fun l -> line b ("                 - " ^ truncate 160 (oneline l))) logs);
    Buffer.add_char b '\n'
  end

(* the Rust-style "help" — what to check and why, tuned to THIS failure mode *)
let render_hint b ~c (d : Diag.t) =
  let say lines = line b ("  " ^ c.sect "hint"); List.iter (fun l -> line b ("      " ^ l)) lines; Buffer.add_char b '\n' in
  match d.Diag.reason with
  | Diag.No_match _ ->
    say [ "Nothing matched the selector. Check for a typo, an element that has not"; "rendered yet (did the previous navigation/hydration finish?), or content of a"; "frame: name the frame first, \"iframe >> .button\" (one of another site stays closed)." ]
  | Diag.Bad_selector _ ->
    say [ "CSS, text=…, button=…, label=…, :has-text(\"…\"), nth=0, and a >> b for b inside a." ]
  | Diag.Hidden_display _ | Diag.Hidden_visibility _ | Diag.Hidden_opacity | Diag.Zero_size ->
    say [ "The element is in the DOM but not shown. A parent may be collapsed, a"; "show/expand interaction may not have happened, or it is mid-transition." ]
  | Diag.Disabled ->
    say [ "The element is disabled, so a precondition is unmet — e.g. an invalid form,"; "a still-loading state, or a feature flag. Satisfy that first." ]
  | Diag.Covered _ ->
    say [ "Another element sits on top at the click point — typically an overlay, modal,"; "cookie banner, or sticky header. Dismiss/scroll past it before interacting." ]
  | Diag.Not_hit_testable ->
    say [ "The element is technically visible but not at a hit-testable point (likely"; "scrolled off-screen or clipped by an ancestor with overflow:hidden)." ]
  | Diag.Still_visible ->
    say [ "It was expected to disappear. A close/dismiss/await did not take effect, or"; "the wait was too short for an exit animation." ]
  | Diag.Still_present _ ->
    say [ "Elements that should have been removed are still present — a delete/clear did"; "not complete, or a re-render kept them." ]
  | Diag.Wrong_count _ ->
    say [ "The list rendered a different number of items than expected — check the data"; "source, filtering, or pagination." ]
  | Diag.Text_mismatch _ when d.Diag.other <> None ->
    say [ "Say which one is meant, by what it says or by where it is: li:has-text(\"…\"),"; ".cart li, or its number, li nth=1 (from 0; nth=-1 is the last)." ]
  | Diag.Text_mismatch _ | Diag.Texts_mismatch _ ->
    say [ "The element is correct; only its text differs. Compare the lines above —"; "likely wrong data, formatting, or an off-by-one." ]
  | Diag.Value_mismatch _ ->
    say [ "The input's value differs. The fill may not have applied, or a mask/formatter"; "transformed it. The match is exact." ]
  | Diag.Checked_mismatch _ ->
    say [ "The checkbox/radio's checked PROPERTY (its live state, not the HTML attribute) is not what was"; "expected — a click may not have toggled it, or a re-render reset it." ]
  | Diag.No_option _ ->
    say [ "Pick an option by its value or by the label a person reads; the options are listed above." ]
  | Diag.Attr_absent | Diag.Attr_mismatch _ ->
    say [ "The attribute is missing or has a different value than expected." ]
  | Diag.Url_mismatch _ ->
    say [ "Navigation went somewhere else — a redirect, the wrong link, or a full reload"; "that reset client state. Compare expected vs actual above." ]
  | Diag.Js_false ->
    say [ "The predicate never became true within the timeout. Check the expression and"; "the application state it depends on." ]
  | Diag.Js_threw _ ->
    say [ "The predicate threw — fix the expression or the page state it assumes (the"; "error message is above)." ]
  | Diag.Nav_error e when Hunt_unit.contains e "NAME_NOT_RESOLVED" ->
    say [ "Pages of a test have no internet. Answer the address yourself with intercept, or set"; "HUNT_INTERNET=1. A name that ends in .test or .localhost is this machine." ]
  | Diag.Nav_error _ ->
    say [ "The browser could not load the URL — the server may be down or unreachable,"; "the URL may be wrong, or a network error occurred." ]
  | Diag.Nav_timeout ->
    say [ "The page started loading but never fired 'load' — the server may be slow, or a"; "resource (script/stylesheet/XHR) hung. Check the server and the network." ]
  | Diag.Too_wide _ | Diag.In_frame _ | Diag.Still_enabled | Diag.Moving | Diag.Out_of_view | Diag.Not_focused _ | Diag.Refused _ | Diag.Nothing_came _ | Diag.Style_mismatch _
  | Diag.Logged | Diag.Picture _ | Diag.Backend_error _ | Diag.Unknown _ -> ()

(* the report of a failed test, under its name *)
let render ?(color = false) (f : t) : string =
  let c = if color then ansi else plain in
  let b = Buffer.create 1024 in
  (match f.kind with
   | Assertion -> ()
   | Errored e -> List.iter (line b) (String.split_on_char '\n' e); Buffer.add_char b '\n'
   | Timed_out { seconds; slow } -> line b (c.warn "timed out" ^ Printf.sprintf ": over its budget of %.0f s%s" seconds slow); Buffer.add_char b '\n');
  render_trace b ~c f.trace;
  (match List.rev f.trace with
   | { status = Failed (cond, d); _ } :: _ -> render_what b ~c cond d; render_page b ~c d; render_hint b ~c d
   | _ -> ());
  Option.iter (fun path -> line b ("  " ^ c.sect "screenshot"); line b ("      " ^ path)) f.screenshot;
  String.trim (Buffer.contents b) |> fun s -> if f.kind = Assertion then "  " ^ s else s
