(* An in-memory page. The model is a static
   world: [wait cond] checks the condition against the world RIGHT NOW and returns Ok or a
   timeout Diag — fully deterministic, no clock, no polling. (Real evented waiting over
   time is for test/live; here it is the steps, their conditions and their reports.) An [on_action] hook lets a
   click/fill mutate the world, modelling "the app reacting". *)

module Cond = Hunt.Private.Backend.Cond
module Diag = Hunt.Private.Backend.Diag
module Action = Hunt.Private.Backend.Action

let contains = Hunt.Unit.contains

type world = {
  mutable url : string;
  mutable visible : string list;
  mutable texts : (string * string) list;
  mutable values : (string * string) list;
  mutable checked : (string * bool) list;
  mutable attrs : (string * string * string) list;
  mutable counts : (string * int) list;
  mutable clicked : string list;
  mutable filled : (string * string) list;
  mutable pressed : (string * string) list;
  mutable uploaded : (string * string * string * string) list; (* selector, filename, content type, data *)
  mutable dragged : (string * string) list; (* source, target *)
  (* test fixtures for the rich diagnostics: a present-but-not-shown element's specific
     reason, an element's outerHTML, captured console lines, and a multi-part selector probe *)
  mutable hidden : (string * Diag.reason) list;
  mutable outer : (string * string) list;
  mutable probe : (string * (string * bool) list) list;
  mutable logs : string list;
  mutable patience : float list;  (* how long each wait was given *)
  mutable size : int * int;
  mutable said : string list;  (* what the page does on its own *)
  mutable on_action : world -> unit;
}

let world () =
  { url = "/"; visible = []; texts = []; values = []; checked = []; attrs = []; counts = [];
    clicked = []; filled = []; pressed = []; uploaded = []; dragged = []; hidden = []; outer = []; probe = [];
    logs = []; patience = []; size = (1280, 800); said = []; on_action = (fun _ -> ()) }

type t = world

let is_vis w s = List.mem s w.visible
let is_present w s = is_vis w s || List.mem_assoc s w.texts || List.mem_assoc s w.counts
let n_match w s = match List.assoc_opt s w.counts with Some n -> n | None -> if is_vis w s then 1 else 0

let holds w (c : Cond.t) =
  match c with
  | Visible s | Actionable s -> is_vis w s
  | Hidden s -> not (is_vis w s)
  | Present s -> is_present w s
  | Detached s -> n_match w s = 0 && not (is_present w s)
  | Text (s, t) -> ( match List.assoc_opt s w.texts with Some x -> contains x t | None -> false )
  | Value (s, v) -> List.assoc_opt s w.values = Some v
  | Checked (s, b) -> List.assoc_opt s w.checked = Some b
  | Attr (s, n, v) -> List.exists (fun (a, b, c) -> a = s && b = n && c = v) w.attrs
  | Count (s, n) -> n_match w s = n
  | Url u -> contains w.url u
  | No_errors -> w.logs = []
  | Text_is (s, t) -> List.assoc_opt s w.texts = Some t
  | Text_not (s, t) -> ( match List.assoc_opt s w.texts with Some x -> not (contains x t) | None -> false )
  | Url_is u -> w.url = u
  | Js _ | Texts _ | Enabled _ | Focused _ | In_view _ | Style _ | Fits _ -> false (* the fake cannot evaluate JS; such conditions are real-browser only *)

(* Pick the precise [Diag.reason] for an unmet condition, mirroring what the real in-page
   harness computes — so the DSL→reason mapping and the formatter are proven on the fake,
   deterministically, for every failure mode. *)
let diag w (c : Cond.t) : Diag.t =
  let sel = Cond.selector c in
  let matched = match sel with Some s -> n_match w s | None -> -1 in
  let outer_html = match sel with Some s -> List.assoc_opt s w.outer | None -> None in
  let probe = match sel with Some s -> ( match List.assoc_opt s w.probe with Some p -> p | None -> [] ) | None -> [] in
  let reason : Diag.reason =
    match c with
    | Visible s | Actionable s ->
      if not (is_present w s) then Diag.No_match ""
      else ( match List.assoc_opt s w.hidden with Some r -> r | None -> Diag.Hidden_display "none" )
    | Present _ -> Diag.No_match ""
    | Hidden _ -> Diag.Still_visible
    | Detached s -> Diag.Still_present (n_match w s)
    | Text (s, _) | Text_is (s, _) | Text_not (s, _) -> ( match List.assoc_opt s w.texts with Some x -> Diag.Text_mismatch x | None -> Diag.No_match "" )
    | Value (s, _) -> if not (is_present w s) then Diag.No_match "" else Diag.Value_mismatch (List.assoc_opt s w.values)
    | Checked (s, _) -> ( match List.assoc_opt s w.checked with Some b -> Diag.Checked_mismatch b | None -> Diag.No_match "" )
    | Attr (s, n, _) ->
      if not (is_present w s) then Diag.No_match ""
      else ( match List.find_map (fun (a, b, cc) -> if a = s && b = n then Some cc else None) w.attrs with
             | Some actual -> Diag.Attr_mismatch actual | None -> Diag.Attr_absent )
    | Count _ -> Diag.Wrong_count (if matched < 0 then 0 else matched)
    | Url _ | Url_is _ -> Diag.Url_mismatch w.url
    | Js _ -> Diag.Js_false
    | No_errors -> Diag.Logged
    | Texts _ | Enabled _ | Focused _ | In_view _ | Style _ | Fits _ -> Unknown "not on a fake page"
  in
  Diag.make ~selector:sel ~matched ~outer_html ~probe ~url:w.url ~ready:"complete" ~logs:w.logs reason

let navigate w ~url ~timeout:_ = w.url <- url; Ok ()
let wait w c ~timeout = w.patience <- timeout :: w.patience; if holds w c then Ok () else Error (diag w c)

let act w ~selector (action : Action.t) ~timeout =
  Result.bind (wait w (Action.needs selector action) ~timeout) @@ fun () ->
  let done_ () = w.on_action w; Ok () in
  match action with
  | Click _ -> w.clicked <- selector :: w.clicked; done_ ()
  | Fill value ->
    w.filled <- (selector, value) :: w.filled;
    w.values <- (selector, value) :: List.remove_assoc selector w.values;
    done_ ()
  | Press key -> w.pressed <- (selector, key) :: w.pressed; done_ ()
  | Upload files -> List.iter (fun (f : Action.file) -> w.uploaded <- (selector, f.filename, f.content_type, f.data) :: w.uploaded) files; done_ ()
  | Drag target -> Result.bind (wait w (Visible target) ~timeout) (fun () -> w.dragged <- (selector, target) :: w.dragged; done_ ())
  | Hold -> w.pressed <- (selector, "mouse down") :: w.pressed; done_ ()
  | Hover | Paste _ | Type _ | Check _ | Focus | Blur | Scroll -> done_ ()

let notes w = let n = w.said in w.said <- []; n
let move _ _ ~timeout:_ = Ok ()

let read_text w ~selector = List.assoc_opt selector w.texts
let read_value w ~selector = List.assoc_opt selector w.values
let read_attr w ~selector ~name = List.find_map (fun (s, n, v) -> if s = selector && n = name then Some v else None) w.attrs
let read_texts w ~selector = Option.to_list (List.assoc_opt selector w.texts)
let read_count w ~selector = n_match w selector
let current_url w = w.url
let eval _ _ = ""
let screenshot _ = None  (* no rendering surface in the in-memory fake *)
let sibling (w : t) = { (world ()) with url = w.url }
let resize w ~width ~height = w.size <- (width, height)
let at_time _ time = if time = "never" then Error (Diag.make (Unknown "not a time")) else Ok ()
let nothing _ ~timeout:_ = Error (Diag.make (Nothing_came "a fake page does nothing on its own"))
let opening w ~prepare:_ = nothing w
let downloading = nothing
let dialog w _ = nothing w
let answer_dialogs _ ~yes:_ ~text:_ = ()
let surround _ _ = ()
let move_clock _ _ = ()
let advance _ _ = Ok ()
let intercept _ _ _ = ()
let hold_back w _ = w.said <- "held back" :: w.said
let answer_again w = w.said <- "sent off" :: w.said
let release w = w.pressed <- ("", "mouse up") :: w.pressed
let before_load _ _ = ()
let sent _ = []
let clipboard _ = ""
let with_passkeys t ~verifies:_ = t
let cookie _ _ = None
let set_cookie _ ~url:_ _ _ = ()
type session = string
let session w = w.url
let resume w url ~timeout:_ = w.url <- url; Ok ()
let picture _ ~selector:_ ~full:_ ~hiding:_ ~timeout:_ = Error "a fake page has no picture"
let picture_difference _ _ _ = Ok (0., "")
