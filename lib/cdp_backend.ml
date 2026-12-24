(* The page backend over a real browser. A test's page is a new tab in a browser context nobody else uses meanwhile, so
   nothing is shared between tests. What happens inside the page is page.js. *)

module J = Yojson.Safe
module Cond = Backend.Cond
module Diag = Backend.Diag
module Action = Backend.Action

(* ── contexts ──
   What pages store belongs to their browser context: cookies, storage, caches. A new context means a new process, and a
   short test would spend most of its time waiting for that. So a context is used again: every test gets a new tab, opened
   while the last one still keeps the process alive, and what that one stored is wiped. If a test may have left more behind
   than a wipe reaches, its context goes with it. *)
module Context = struct
  type t = {
    browser : Cdp.t;
    id : J.t;
    origins : (string, unit) Hashtbl.t;  (* where its pages have been since the last wipe *)
    mutable pages : (string * Cdp.t) list;  (* those of the tests, by their targets *)
    mutable spoilt : bool;
    mutable expecting : ([ `Page of Cdp.t * string | `Address of string ] -> unit) option;  (* a test waits for a page that these open *)
  }

  (* The browser tells of a new tab. Only what a hidden one opens does not come to life at all; its page says at which
     address it would have. *)
  let known : (J.t, t) Hashtbl.t = Hashtbl.create 8

  let watch browser =
    Cdp.on browser "Target.attachedToTarget" (fun p ->
        if Cdp.field "waitingForDebugger" p = `Bool true then
          let info = Cdp.field "targetInfo" p in
          let page = Cdp.open_session ~held:true browser.connection (Cdp.string (Cdp.field "sessionId" p)) in
          match Hashtbl.find_opt known (Cdp.field "browserContextId" info) with
          | Some { expecting = Some arrived; _ } ->
            Cdp.meanwhile browser (fun () ->
                Fun.protect ~finally:(fun () -> try Cdp.release page with Cdp.Protocol_error _ -> ()) (fun () -> arrived (`Page (page, Cdp.string (Cdp.field "targetId" info)))))
          | _ -> Cdp.meanwhile browser (fun () -> Cdp.release page))

  (* From the first page that a test waits for until its context goes, the browser holds every new page at its start. It must
     be the browser, a link to a new tab has no opener; so it holds those of all contexts, and what nobody waits for goes on
     at once. *)
  let holders : t list ref = ref []

  let hold c on =
    let others = List.filter (fun h -> h != c) !holders in
    let was = List.memq c !holders in
    holders := if on then c :: others else others;
    if was <> on && not (List.exists (fun h -> h.browser == c.browser) others) then
      ignore
        (Cdp.call c.browser "Target.setAutoAttach"
           ([ ("autoAttach", `Bool on); ("waitForDebuggerOnStart", `Bool on); ("flatten", `Bool true) ]
            @ if on then [ ("filter", `List [ `Assoc [ ("type", `String "page") ] ]) ] else []))

  let expect c arrived =
    c.expecting <- Some arrived;
    hold c true

  (* a browser would put what a test downloads into the user's own folder *)
  let downloads c how = ignore (Cdp.call c.browser "Browser.setDownloadBehavior" ([ ("browserContextId", c.id) ] @ how))

  let create browser =
    let c = { browser; id = Cdp.field "browserContextId" (Cdp.call browser "Target.createBrowserContext" []); origins = Hashtbl.create 4; pages = []; spoilt = false; expecting = None } in
    Hashtbl.replace known c.id c;
    downloads c [ ("behavior", `String "deny") ];
    c

  (* After this nothing of the page runs any more. One that closed itself is not known to the browser, and has ended too. *)
  let close c (target, page) =
    (try ignore (Cdp.call c.browser "Target.closeTarget" [ ("targetId", `String target) ]) with Cdp.Protocol_error _ -> ());
    match Limit.within 5. (fun () -> Cdp.await_over page) with
    | Ok () -> c.pages <- List.remove_assoc target c.pages
    | Error slow -> Cdp.fail "the last test's page does not close%s" slow

  (* A hidden tab does not go with its context: it would run on, and a minute later the browser would end because of it. *)
  let dispose c =
    hold c false;
    Hashtbl.remove known c.id;
    List.iter (close c) c.pages;
    ignore (Cdp.call c.browser "Target.disposeBrowserContext" [ ("browserContextId", c.id) ])
end

(* page.js, with what the two readers of selectors share *)
let page_script =
  let json (x : J.t) = J.to_string x in
  Printf.sprintf "(%s)(%s,%s);" (String.trim Page_script.source)
    (json (`Assoc (List.map (fun (role, css) -> (role, `String css)) Hunt_unit.Selector.roles)))
    (json (`List (List.map (fun r -> `String r) Hunt_unit.Selector.holds_others)))

(* What a page takes for now: the browser's time, or one that stands still, or one that goes on, so many ms from the real one; and the
   script that says so to each document. *)
type time = Real | Stopped of { ms : float; script : unit -> J.t } | Moved of { by : float; script : unit -> J.t }

type t = {
  page : Cdp.t;
  target : string;
  mutable context : int option;  (* the main frame's current script context; None while a navigation replaces it *)
  arrived : Eio.Condition.t;  (* a context did *)
  loaded : (string, unit) Hashtbl.t;  (* loader ids whose load event fired *)
  waiting : (string, unit Eio.Promise.u) Hashtbl.t;
  home : Context.t;
  mutable time : time;
  mutable siblings : t list;
  mutable moved : unit Eio.Promise.u option;  (* what reload and the history wait for *)
  mutable downloading : (string -> Cdp.J.t -> unit) option;
  mutable yes : bool;  (* the answer to a question *)
  mutable typing : string;
  mutable dialogs : string list;  (* newest first *)
  mutable notes : string list;
  mutable size : int * int;
  mutable media : (string * string) list;
  mutable intercepts : Intercept.t;
  mutable going : bool;  (* the test itself opens a page *)
  mutable held : J.t option;  (* where the mouse is down *)
  mutable back : (string option * J.t list) option;  (* what is to wait, and the requests that do, newest first *)
  mutable open_another : unit -> t;
}

let failed reason = Error (Diag.make reason)
let str s : J.t = `String s

(* ── calling into the page ── *)

let await_context t =
  Cdp.release t.page;
  let rec wait () = match t.context with Some c -> c | None -> Eio.Condition.await_no_mutex t.arrived; wait () in
  match Limit.within 5. wait with
  | Ok c -> c
  | Error slow -> Cdp.fail "the page has no script context (is it still loading?)%s" slow

let evaluate ?timeout t context expr =
  let r =
    Cdp.call ?timeout t.page "Runtime.evaluate"
      [ ("contextId", `Int context); ("expression", `String expr); ("returnByValue", `Bool true); ("awaitPromise", `Bool true) ]
  in
  match Cdp.path [ "exceptionDetails"; "exception"; "description" ] r, Cdp.field "exceptionDetails" r with
  | `String m, _ -> Cdp.fail "the page's script raised %s" m
  | _, `Null -> Cdp.path [ "result"; "value" ] r
  | _, d -> Cdp.fail "the page's script failed: %s" (J.to_string d)

let replaced m = Hunt_unit.contains m "context" || Hunt_unit.contains m "navigated"

(* A navigation may replace the document while a question is on its way. A question is asked again of the new one; an
   action was done, and is not repeated. *)
let ask ?timeout t expr =
  let context = await_context t in
  try evaluate ?timeout t context expr
  with Cdp.Protocol_error m when replaced m ->
    if t.context = Some context then t.context <- None;
    evaluate ?timeout t (await_context t) expr

let act t expr =
  let context = await_context t in
  try evaluate t context expr with Cdp.Protocol_error m when replaced m -> `Null

let js name args = Printf.sprintf "__hunt.%s(%s)" name (String.concat "," (List.map J.to_string args))

(* ── reading ── *)

let text_of = function `String s -> Some s | _ -> None
let read t selector what ?(name = "") () = text_of (ask t (js "read" [ str selector; str what; str name ]))
let read_text t ~selector = read t selector "textContent" ()
let read_value t ~selector = read t selector "value" ()
let read_attr t ~selector ~name = read t selector "attr" ~name ()
let read_texts t ~selector = match ask t (js "readAll" [ str selector ]) with `List l -> List.filter_map text_of l | _ -> []
let read_count t ~selector = Cdp.int (ask t (js "count" [ str selector ]))
let current_url t = Option.value (text_of (ask t "location.pathname+location.search")) ~default:""
let eval t expr = match ask t expr with `String s -> s | `Null -> "" | v -> J.to_string v

(* ── waiting ── *)

let spec (c : Cond.t) : J.t =
  let is kind sel rest = `Assoc (("kind", str kind) :: ("sel", str sel) :: rest) in
  match c with
  | Visible s -> is "visible" s [] | Hidden s -> is "hidden" s [] | Present s -> is "present" s [] | Detached s -> is "detached" s []
  | Text (s, t) -> is "text" s [ ("arg", str t) ] | Text_is (s, t) -> is "text_is" s [ ("arg", str t) ]
  | Text_not (s, t) -> is "text_not" s [ ("arg", str t) ] | Texts (s, l) -> is "texts" s [ ("arg", `List (List.map str l)) ]
  | Enabled (s, b) -> is "enabled" s [ ("arg", `Bool b) ] | Focused s -> is "focused" s [] | In_view s -> is "in_view" s []
  | Style (s, n, v) -> is "style" s [ ("arg", str n); ("arg2", str v) ] | Url_is u -> is "url_is" u [] | Value (s, v) -> is "value" s [ ("arg", str v) ]
  | Checked (s, b) -> is "checked" s [ ("arg", `Bool b) ] | Attr (s, n, v) -> is "attr" s [ ("arg", str n); ("arg2", str v) ]
  | Count (s, n) -> is "count" s [ ("arg", `Int n) ] | Url u -> is "url" u [] | Actionable s -> is "actionable" s []
  | Fits s -> is "fits" s [] | Js e -> is "js" e [] | No_errors -> is "quiet" "" []

let reason name (arg : J.t) : Diag.reason =
  let s = Option.value (text_of arg) ~default:"" in
  let n = Option.value (int_of_string_opt s) ~default:0 in
  match name with
  | "no_match" -> No_match s | "in_frame" -> In_frame s | "bad_selector" -> Bad_selector s | "still_enabled" -> Still_enabled | "moving" -> Moving | "out_of_view" -> Out_of_view
  | "not_focused" -> Not_focused s | "style_mismatch" -> Style_mismatch s
  | "texts_mismatch" -> Texts_mismatch (match arg with `List l -> List.filter_map text_of l | _ -> [])
  | "hidden_display" -> Hidden_display s | "hidden_visibility" -> Hidden_visibility s | "hidden_opacity" -> Hidden_opacity
  | "zero_size" -> Zero_size | "disabled" -> Disabled | "covered" -> Covered s | "not_hit_testable" -> Not_hit_testable
  | "still_visible" -> Still_visible | "still_present" -> Still_present n | "wrong_count" -> Wrong_count n | "text_mismatch" -> Text_mismatch s
  | "value_mismatch" -> Value_mismatch (text_of arg) | "checked_mismatch" -> Checked_mismatch (s = "true") | "attr_absent" -> Attr_absent
  | "attr_mismatch" -> Attr_mismatch s | "url_mismatch" -> Url_mismatch s | "too_wide" -> Too_wide s | "js_false" -> Js_false | "js_threw" -> Js_threw s | "logged" -> Logged
  | other -> Unknown other

let diag selector j =
  let list name read = match Cdp.field name j with `List l -> List.filter_map read l | _ -> [] in
  let string name = Option.value (text_of (Cdp.field name j)) ~default:"" in
  Diag.make ~selector ~matched:(Cdp.int (Cdp.field "matched" j)) ~other:(match Cdp.field "other" j with `Int n -> Some n | _ -> None) ~outer_html:(text_of (Cdp.field "outerHtml" j))
    ~probe:(list "probe" (function `List [ `String p; `Bool b ] -> Some (p, b) | _ -> None))
    ~url:(string "url") ~ready:(string "ready") ~logs:(list "logs" text_of)
    (reason (string "reason") (Cdp.field "arg" j))

let note t s = t.notes <- s :: t.notes
let notes t = let l = List.rev t.notes in t.notes <- []; l

(* the report says it of a slow machine, which had more time than the step was given *)
let mention t slow = if slow <> "" then note t (String.trim slow)
let over t limit = Limit.over limit && (mention t (Limit.words limit); true)
let within t timeout f = Result.map_error (mention t) (Limit.within timeout f)

(* The page's own timer ends the wait, since it can say why; this side's limit is for a page that no longer answers. If the machine
   is slow, or stood still meanwhile, the page is asked again for as long as that has left. *)
let rec until ?(again = false) t selector ~limit expr =
  let left = Limit.left limit in
  match Limit.beside limit (fun () -> ask ~timeout:(left +. 5.) t (expr ~again (int_of_float (left *. 1000.)))) with
  | r when Cdp.field "ok" r = `Bool true -> Ok r
  | r -> if Cdp.field "late" r = `Bool true && not (over t limit) then until ~again:true t selector ~limit expr else Error (diag selector (Cdp.field "diag" r))
  | exception Cdp.Protocol_error m -> failed (Backend_error m)

let wait_for t cond ~limit = Result.map ignore (until t (Cond.selector cond) ~limit (fun ~again ms -> js "wait" [ spec cond; `Int ms; `Bool again ]))
let wait t cond ~timeout = wait_for t cond ~limit:(Limit.start timeout)

(* ── acting ── *)

(* where the mouse has to be, once the element can be used *)
let aim t selector ~limit = until t (Some selector) ~limit (fun ~again:_ ms -> js "aim" [ str selector; `Int ms ])

let mouse t kind at more () =
  Cdp.tell t.page "Input.dispatchMouseEvent" ([ ("type", str kind); ("x", Cdp.field "x" at); ("y", Cdp.field "y" at) ] @ more)

(* it was somewhere else each time the mouse came *)
let missed selector = Error (Diag.make ~selector:(Some selector) Moving)

(* the browser takes events in the order they are sent, so none has to wait for the one before *)
let rec click t ~selector ~right ~times ~holding ~limit =
  Result.bind (aim t selector ~limit) @@ fun r ->
  let at = Cdp.field "at" r in
  let held = [ ("modifiers", `Int holding) ] in
  let press n =
    let button = held @ [ ("button", str (if right then "right" else "left")); ("clickCount", `Int n) ] in
    [ mouse t "mousePressed" at button; mouse t "mouseReleased" at button ]
  in
  Eio.Fiber.all (mouse t "mouseMoved" at held :: List.concat (List.init times (fun i -> press (i + 1))));
  if act t (js "landed" []) = `Bool false then if over t limit then missed selector else click t ~selector ~right ~times ~holding ~limit
  else begin
    (match Cdp.field "of" r with `Int n when n > 1 -> note t (Printf.sprintf "%d match; it was the first that can be seen" n) | _ -> ());
    Ok ()
  end

(* the button goes down like that of a click, and stays there *)
let rec hold t ~selector ~limit =
  Result.bind (aim t selector ~limit) @@ fun r ->
  let at = Cdp.field "at" r and button = [ ("button", str "left"); ("clickCount", `Int 1) ] in
  Eio.Fiber.all [ mouse t "mouseMoved" at []; mouse t "mousePressed" at button ];
  t.held <- Some at;
  if act t (js "landed" []) = `Bool false then (release t; if over t limit then missed selector else hold t ~selector ~limit) else Ok ()

and release t =
  let up at = try mouse t "mouseReleased" at [ ("button", str "left"); ("clickCount", `Int 1) ] () with Cdp.Protocol_error _ -> () in
  Option.iter (fun at -> t.held <- None; up at) t.held

let stroke t (k : Keys.t) =
  let send kind more () =
    
    Cdp.tell t.page "Input.dispatchKeyEvent"
      ([ ("type", str kind); ("key", str k.key); ("code", str k.code); ("windowsVirtualKeyCode", `Int k.number); ("modifiers", `Int k.modifiers) ] @ more)
  in
  let commands = if k.commands = [] then [] else [ ("commands", `List (List.map str k.commands)) ] in
  [ (if k.text = "" then send "rawKeyDown" commands else send "keyDown" [ ("text", str k.text); ("unmodifiedText", str k.text) ]); send "keyUp" [] ]

let characters s =
  let rec go i = if i >= String.length s then [] else let n = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in String.sub s i n :: go (i + n) in
  go 0

let refusal selector r value : (unit, Diag.t) result =
  match Cdp.field "options" r, Cdp.field "refused" r with
  | `List options, _ -> Error (Diag.make ~selector:(Some selector) (No_option (value, List.filter_map text_of options)))
  | _, `String why -> Error (Diag.make ~selector:(Some selector) (Refused why))
  | _ -> Ok ()

let act t ~selector (action : Action.t) ~timeout =
  let limit = Limit.start timeout in
  let ( let* ) = Result.bind in
  let ready () = wait_for t (Action.needs selector action) ~limit in
  let on_page name args = ignore (act t (js name (str selector :: args))); Ok () in
  match action with
  | Click { right; times; holding } ->
    let holding =
      match holding with
      | None -> 0
      | Some k -> ( match Keys.modifier k with Some bit -> bit | None -> failwith (Printf.sprintf "~holding is Shift, Control, Alt, Meta or Mod, not %S" k))
    in
    click t ~selector ~right ~times ~holding ~limit
  | Hold -> hold t ~selector ~limit
  | Paste text -> let* () = ready () in let* () = on_page "focus" [] in on_page "paste" [ str text ]
  | Hover ->
    let* r = until t (Some selector) ~limit (fun ~again ms -> js "wait" [ spec (Actionable selector); `Int ms; `Bool again ]) in
    mouse t "mouseMoved" (Cdp.field "at" r) [] ();
    Ok ()
  | Fill value -> let* () = ready () in refusal selector (act t (js "fill" [ str selector; str value ])) value
  | Type text ->
    let* () = ready () in
    let* () = on_page "focus" [] in
    Eio.Fiber.all (List.concat_map (fun c -> stroke t (Keys.parse (match c with "\n" -> "Enter" | "\t" -> "Tab" | c -> c))) (characters text));
    Ok ()
  | Press key ->
    let k = Keys.parse key in
    let* () = ready () in
    let* () = on_page "focus" [] in
    Eio.Fiber.all (stroke t k);
    Ok ()
  | Check on ->
    let* () = ready () in
    if ask t (js "isChecked" [ str selector ]) = `Bool on then Ok ()
    else let* () = click t ~selector ~right:false ~times:1 ~holding:0 ~limit in wait_for t (Checked (selector, on)) ~limit
  | Focus -> let* () = ready () in on_page "focus" []
  | Blur -> let* () = ready () in on_page "blur" []
  | Scroll -> let* () = ready () in on_page "scrollTo" []
  | Upload files ->
    let* () = ready () in
    on_page "upload" [ `List (List.map (fun (f : Action.file) -> `List [ str f.filename; str f.content_type; str (Base64.encode_string f.data) ]) files) ]
  | Drag onto -> (
    let* () = ready () in
    let* () = wait_for t (Visible onto) ~limit in
    match act t (js "drag" [ str selector; str onto ]) with
    | `Assoc _ as path ->
      let from = Cdp.field "from" path and into = Cdp.field "to" path in
      let number j = match j with `Int i -> float i | `Float f -> f | _ -> 0. in
      let between n = (* a page takes the first small moves for the start of a drag *)
        let mid k = `Float (number (Cdp.field k from) +. ((number (Cdp.field k into) -. number (Cdp.field k from)) *. n)) in
        `Assoc [ ("x", mid "x"); ("y", mid "y") ]
      in
      let down = [ ("button", str "left"); ("buttons", `Int 1) ] and button = [ ("button", str "left"); ("clickCount", `Int 1) ] in
      Eio.Fiber.all
        ([ mouse t "mouseMoved" from []; mouse t "mousePressed" from button ]
        @ List.map (fun n -> mouse t "mouseMoved" (between n) down) [ 0.1; 0.3; 0.5; 0.7; 0.9; 1.; 1. ]
        @ [ mouse t "mouseReleased" into button ]);
      Ok ()
    | _ -> Ok ())

(* ── navigating: over when the load event of this very navigation fires, known by its loader id ── *)

let going t f = t.going <- true; Fun.protect ~finally:(fun () -> t.going <- false) f

let navigate t ~url ~timeout =
  going t @@ fun () ->
  (* the browser remembers a name and password given in an address *)
  if String.contains url '@' then t.home.spoilt <- true;
  match Cdp.call ~timeout t.page "Page.navigate" [ ("url", str url) ] with
  | exception Cdp.Protocol_error m -> failed (Backend_error m)
  | r -> (
    match Cdp.field "errorText" r, Cdp.field "loaderId" r with
    | `String e, _ when e <> "" -> failed (Nav_error e)
    | _, `String loader when loader <> "" ->
      if Hashtbl.mem t.loaded loader then Ok ()
      else begin
        let loaded, resolve = Eio.Promise.create () in
        Hashtbl.replace t.waiting loader resolve;
        match within t timeout (fun () -> Eio.Promise.await loaded) with
        | Ok () -> Ok ()
        | Error () -> Hashtbl.remove t.waiting loader; failed Nav_timeout
      end
    | _ -> Ok () (* the same document: only the #fragment changed *))

(* Reloading, and the history: over with the load event, or at once if the document stays or comes back as it was. *)
let move t how ~timeout =
  going t @@ fun () ->
  let over, resolve = Eio.Promise.create () in
  let go name args =
    t.moved <- Some resolve;
    match within t timeout (fun () -> Cdp.tell t.page name args; Eio.Promise.await over) with
    | Ok () -> Ok ()
    | Error () -> t.moved <- None; failed Nav_timeout
    | exception Cdp.Protocol_error m -> t.moved <- None; failed (Backend_error m)
  in
  match how with
  | `Reload -> go "Page.reload" []
  | (`Back | `Forward) as how -> (
    let history = Cdp.call t.page "Page.getNavigationHistory" [] in
    let entries = match Cdp.field "entries" history with `List l -> l | _ -> [] in
    let i = Cdp.int (Cdp.field "currentIndex" history) + if how = `Back then -1 else 1 in
    match if i < 0 then None else List.nth_opt entries i with
    | Some e when Cdp.field "url" e <> `String "about:blank" -> go "Page.navigateToHistoryEntry" [ ("entryId", Cdp.field "id" e) ]
    | _ -> failed (Nav_error (if how = `Back then "there is no page before this one" else "there is no page after this one")))

let over_with t = Option.iter (fun resolve -> t.moved <- None; Eio.Promise.resolve resolve ()) t.moved

(* ── questions ── *)

let answer_dialogs t ~yes ~text = t.yes <- yes; t.typing <- text

(* The page stands still until it is answered, so this happens at once and by itself. *)
let answer t event =
  let kind = Cdp.string (Cdp.field "type" event) and message = Cdp.string (Cdp.field "message" event) in
  let yes = match kind with "alert" | "beforeunload" -> true | _ -> t.yes in
  t.dialogs <- message :: t.dialogs;
  if kind <> "beforeunload" then
    note t
      (Printf.sprintf "%s %S%s" kind message
         (match kind, yes with "alert", _ -> "" | "prompt", true -> Printf.sprintf " got %S" t.typing | _, true -> " got yes" | _, false -> " got no; accept_dialogs says yes"));
  Cdp.meanwhile t.page (fun () -> Cdp.tell t.page "Page.handleJavaScriptDialog" [ ("accept", `Bool yes); ("promptText", str t.typing) ]);
  Eio.Condition.broadcast t.arrived

let awaited t timeout f what = match within t timeout f with Ok r -> Ok r | Error () -> failed (Nothing_came (what ()))

let dialog t text ~timeout =
  let rec look () = if not (List.exists (fun m -> Hunt_unit.contains m text) t.dialogs) then (Eio.Condition.await_no_mutex t.arrived; look ()) in
  awaited t timeout look (fun () ->
      match t.dialogs with [] -> "no dialog appeared" | l -> "no such dialog; there was " ^ String.concat ", " (List.rev_map (Printf.sprintf "%S") l))

(* ── what a page downloads ── *)

let downloading t =
  let dir = Leftovers.folder "download" in
  let done_, resolve = Eio.Promise.create () in
  let name = ref "" in
  t.downloading <-
    Some
      (fun event p ->
        match event, Cdp.field "state" p with
        | "begin", _ -> name := Cdp.string (Cdp.field "suggestedFilename" p)
        | _, `String "completed" -> ignore (Eio.Promise.try_resolve resolve (Cdp.string (Cdp.field "guid" p)))
        | _ -> ());
  Context.downloads t.home [ ("behavior", str "allowAndName"); ("downloadPath", str dir); ("eventsEnabled", `Bool true) ];
  fun ~timeout ->
    Fun.protect ~finally:(fun () -> t.downloading <- None; Context.downloads t.home [ ("behavior", str "deny") ]; Leftovers.remove dir) @@ fun () ->
    awaited t timeout (fun () -> Eio.Promise.await done_) (fun () -> if !name = "" then "nothing was downloaded" else !name ^ " did not arrive in time")
    |> Result.map (fun guid -> { Action.filename = !name; content_type = ""; data = Hunt_unit.Build.read (Filename.concat dir guid) })

(* ── the world around the page ── *)

let resize t ~width ~height =
  t.size <- (width, height);
  let mobile = List.mem_assoc "mobile" t.media in
  
  Cdp.tell t.page "Emulation.setDeviceMetricsOverride"
    [ ("width", `Int width); ("height", `Int height); ("deviceScaleFactor", `Int 1); ("mobile", `Bool mobile) ]

let on_new_document t source =
  let answer = Cdp.send t.page "Page.addScriptToEvaluateOnNewDocument" [ ("source", str source) ] in
  let id () = Cdp.field "identifier" (answer ()) in
  if not t.page.held then ignore (id ());
  id

let forget t script = Cdp.tell t.page "Page.removeScriptToEvaluateOnNewDocument" [ ("identifier", script ()) ]
let before_load t source = let _id : unit -> J.t = on_new_document t source in ()

let surround t (s : Backend.Surroundings.t) =
  let emulate name args = Cdp.tell t.page ("Emulation." ^ name) args in
  let set key value = t.media <- (match value with Some v -> (key, v) :: List.remove_assoc key t.media | None -> t.media) in
  let choose a b = Option.map (fun on -> if on then a else b) in
  if s.dark <> None || s.reduced_motion <> None || s.print <> None then begin
    set "prefers-color-scheme" (choose "dark" "light" s.dark);
    set "prefers-reduced-motion" (choose "reduce" "no-preference" s.reduced_motion);
    set "print" (choose "print" "" s.print);
    let features = List.filter (fun (k, _) -> String.starts_with ~prefix:"prefers" k) t.media in
    emulate "setEmulatedMedia"
      [ ("media", str (Option.value (List.assoc_opt "print" t.media) ~default:""));
        ("features", `List (List.map (fun (k, v) -> `Assoc [ ("name", str k); ("value", str v) ]) features)) ]
  end;
  Option.iter
    (fun mobile ->
      t.media <- (if mobile then [ ("mobile", "") ] else []) @ List.remove_assoc "mobile" t.media;
      resize t ~width:(fst t.size) ~height:(snd t.size);
      emulate "setTouchEmulationEnabled" [ ("enabled", `Bool mobile) ])
    s.mobile;
  Option.iter
    (fun offline ->
      Cdp.tell t.page "Network.enable" [];
      Cdp.tell t.page "Network.emulateNetworkConditions"
        [ ("offline", `Bool offline); ("latency", `Int 0); ("downloadThroughput", `Int (-1)); ("uploadThroughput", `Int (-1)) ];
      ignore (ask t (js "connected" [ `Bool (not offline) ])))
    s.offline;
  Option.iter
    (fun hidden ->
      let say = js "hide" [ `Bool hidden ] in
      before_load t say;
      ignore (ask t say))
    s.hidden;
  Option.iter
    (fun locale ->
      emulate "setLocaleOverride" [ ("locale", str locale) ];
      (* and what the page and the server are told *)
      emulate "setUserAgentOverride" [ ("userAgent", ask t "navigator.userAgent"); ("acceptLanguage", str locale) ])
    s.locale;
  Option.iter (fun zone -> emulate "setTimezoneOverride" [ ("timezoneId", str zone) ]) s.timezone;
  Option.iter (fun (lat, lon) -> emulate "setGeolocationOverride" [ ("latitude", `Float lat); ("longitude", `Float lon); ("accuracy", `Int 1) ]) s.location;
  let allow = s.allow @ if s.location <> None then [ "geolocation" ] else [] in
  if allow <> [] then begin
    t.home.spoilt <- true;
    ignore
      (Cdp.call t.home.browser "Browser.grantPermissions" [ ("permissions", `List (List.map str allow)); ("browserContextId", t.home.id) ])
  end

let cookies t = match Cdp.field "cookies" (Cdp.call t.home.browser "Storage.getCookies" [ ("browserContextId", t.home.id) ]) with `List l -> l | _ -> []
let set_cookies t l = ignore (Cdp.call t.home.browser "Storage.setCookies" [ ("cookies", `List l); ("browserContextId", t.home.id) ])

(* so many seconds less to live; the browser forgets those whose time is up *)
let age_cookies t seconds =
  let older c = match c with
    | `Assoc fields -> (
      match List.assoc_opt "expires" fields with
      | Some ((`Int _ | `Float _) as e) when J.Util.to_number e > 0. -> Some (`Assoc (("expires", `Float (Float.max 1. (J.Util.to_number e -. seconds))) :: List.remove_assoc "expires" fields))
      | _ -> None)
    | _ -> None
  in
  match List.filter_map older (cookies t) with [] -> () | l -> set_cookies t l

(* the clock of the documents opened from now on *)
let set_time t time =
  let was = t.time in
  let script clock = on_new_document t (js "clock" clock) in
  t.time <- (match time with
    | `Real -> Real
    | `Stopped ms -> Stopped { ms; script = script [ `Float ms; `Bool false ] }
    | `Moved by -> Moved { by; script = script [ `Float by; `Bool true ] });
  match was with Real -> () | Stopped { script; _ } | Moved { script; _ } -> forget t script

let at_time t time =
  match ask t (Printf.sprintf "new Date(%s).getTime()" (J.to_string (str time))) with
  | (`Int _ | `Float _ | `Intlit _) as ms -> set_time t (`Stopped (Yojson.Safe.Util.to_number ms)); Ok ()
  | _ -> failed (Unknown (Printf.sprintf "%S is not a time; write it like 2026-01-02T09:00:00Z" time))

let move_clock t ns = set_time t (`Moved (float_of_int ns /. 1e6))

let advance t seconds =
  let ms = seconds *. 1000. in
  (match t.time with
   | Real -> ()
   | Stopped s -> set_time t (`Stopped (s.ms +. ms))
   | Moved m -> set_time t (`Moved (m.by +. ms)));
  age_cookies t seconds;
  match ask ~timeout:30. t (js "advance" [ `Float ms ]) with
  | _ -> Ok ()
  | exception Cdp.Protocol_error m -> failed (Unknown m)

(* ── requests, on their way ── *)

let watch_requests t =
  let all = [ ("patterns", `List [ `Assoc [ ("urlPattern", str "*") ] ]) ] in
  if t.back = None && t.intercepts = Intercept.none then Cdp.tell t.page "Fetch.disable" []
  else Cdp.tell t.page "Fetch.enable" (if t.back = None then Intercept.patterns t.intercepts else all)

let intercept t address answer =
  t.intercepts <- Intercept.add address answer t.intercepts;
  watch_requests t

let decide t event =
  let name, args =
    try Intercept.decide t.intercepts ~sleep:Ambient.sleep event
    with e when (match e with Eio.Cancel.Cancelled _ -> false | _ -> true) ->
      note t ("intercept raised: " ^ Hunt_unit.describe e);
      ("Fetch.failRequest", [ ("requestId", Cdp.field "requestId" event); ("errorReason", str "Failed") ])
  in
  Cdp.tell t.page name args

(* without a word on which, what asks for data waits, and not what the page is made of *)
let waits t only event =
  let r = Cdp.field "request" event in
  match only with
  | Some what -> List.exists (fun part -> Hunt_unit.contains (Cdp.string (Cdp.field part r)) what) [ "url"; "postData" ]
  | None -> ( match Cdp.string (Cdp.field "resourceType" event) with "Document" -> not t.going | "XHR" | "Fetch" | "EventSource" -> true | _ -> false)

let intercepted t event =
  match t.back with
  | Some (only, waiting) when waits t only event -> t.back <- Some (only, event :: waiting)
  | _ -> Cdp.meanwhile t.page (fun () -> decide t event)

let hold_back t only =
  t.back <- Some (only, []);
  watch_requests t;
  ignore (ask t (js "holdBack" [ (match only with Some s -> str s | None -> `Null) ]))

let answer_again t =
  let waiting = match t.back with Some (_, l) -> List.rev l | None -> [] in
  t.back <- None;
  try
    List.iter (fun event -> try decide t event with Cdp.Protocol_error _ -> () (* the page gave it up meanwhile *)) waiting;
    ignore (ask t (js "sendOff" []));
    watch_requests t
  with Cdp.Protocol_error _ -> ()

let sent t = match ask t (js "sent" []) with `List l -> List.filter_map text_of l | _ -> []
let clipboard t = Option.value (text_of (ask t (js "copied" []))) ~default:""

(* ── who this is ── *)

let cookie t name =
  List.find_map (fun c -> if Cdp.field "name" c = `String name then text_of (Cdp.field "value" c) else None) (cookies t)

let set_cookie t ~url name value = set_cookies t [ `Assoc [ ("name", str name); ("value", str value); ("url", str url) ] ]

type session = { cookies : J.t list; url : string; origin : string; stored : string }

let session t =
  { cookies = cookies t; url = eval t "location.href"; origin = eval t "location.origin"; stored = eval t "try { JSON.stringify(localStorage) } catch { '{}' }" }

let resume t s ~timeout =
  if s.cookies <> [] then set_cookies t s.cookies;
  let script =
    on_new_document t
      (Printf.sprintf "if (location.origin === %s) for (const [k, v] of Object.entries(%s)) localStorage.setItem(k, v)" (J.to_string (str s.origin)) s.stored)
  in
  let r = navigate t ~url:s.url ~timeout in
  forget t script;
  r

(* ── pictures ── *)

let capture t clip =
  let clip = match clip with `Null -> [] | c -> [ ("clip", c); ("captureBeyondViewport", `Bool true) ] in
  match Cdp.field "data" (Cdp.call t.page "Page.captureScreenshot" clip) with
  | `String s -> Base64.decode_exn s
  | _ -> Cdp.fail "no screenshot"

(* the page is about to go, or is already broken: a picture is a bonus *)
let screenshot t = try Some (capture t `Null) with Cdp.Protocol_error _ -> None

let picture t ~selector ~full ~hiding ~timeout =
  let limit = Limit.start timeout in
  let take () = capture t (ask t (js "still" (`Bool full :: List.map (function Some s -> str s | None -> `Null) [ selector; hiding ]))) in
  let rec settle before =
    let now = take () in
    if String.equal before now then Ok now
    else if Limit.over limit then Error (Printf.sprintf "the page kept changing for %.0f s%s; there is no picture to compare" timeout (Limit.words limit))
    else (Limit.rest limit 0.03; settle now)
  in
  match settle (take ()) with
  | r -> ignore (ask t (js "unfrozen" [])); r
  | exception Cdp.Protocol_error m -> Error m

let picture_difference t before after =
  match ask t (js "difference" [ str (Base64.encode_string before); str (Base64.encode_string after) ]) with
  | exception Cdp.Protocol_error m -> Error m
  | r -> (
    match Cdp.field "share" r, Cdp.field "png" r with
    | `Float share, `String png -> Ok (share, Base64.decode_exn png)
    | `Int share, `String png -> Ok (float share, Base64.decode_exn png)
    | _ -> Error "the pictures could not be compared")

(* ── a page of its own ── *)

(* not what this machine happens to be set to *)
let usual : Backend.Surroundings.t =
  { dark = Some false; reduced_motion = Some false; print = None; mobile = None; offline = None; hidden = None; locale = None; timezone = None; location = None; allow = [] }

let rec create ~headed (home : Context.t) =
  let target =
    Cdp.string
      (Cdp.field "targetId"
         (Cdp.call home.browser "Target.createTarget" [ ("url", str "about:blank"); ("browserContextId", home.id); ("hidden", `Bool (Chrome.hides_tabs ~headed)) ]))
  in
  adopt ~headed home (Cdp.attach home.browser target) target

and adopt ~headed (home : Context.t) (page : Cdp.t) target =
  let t =
    { page; target; context = None; arrived = Eio.Condition.create (); loaded = Hashtbl.create 8;
      waiting = Hashtbl.create 8; home; time = Real; siblings = []; moved = None; downloading = None; yes = false; typing = "";
      dialogs = []; notes = []; size = (1280, 800); media = []; intercepts = Intercept.none; going = false; held = None; back = None;
      open_another = (fun () -> create ~headed (Context.create home.browser)) }
  in
  home.pages <- (target, page) :: home.pages;
  let main p = Cdp.field "frameId" p = `String target in
  (* listen first, then switch the events on: the first ones count *)
  Cdp.on page "Runtime.executionContextCreated" (fun p ->
      let c = Cdp.field "context" p in
      if Cdp.path [ "auxData"; "isDefault" ] c = `Bool true && Cdp.path [ "auxData"; "frameId" ] c = `String target then begin
        t.context <- Some (Cdp.int (Cdp.field "id" c));
        Eio.Condition.broadcast t.arrived
      end);
  Cdp.on page "Runtime.executionContextDestroyed" (fun p -> if Some (Cdp.int (Cdp.field "executionContextId" p)) = t.context then t.context <- None);
  Cdp.on page "Runtime.executionContextsCleared" (fun _ -> t.context <- None);
  Cdp.on page "Page.lifecycleEvent" (fun p ->
      if Cdp.field "name" p = `String "load" then begin
        let loader = Cdp.string (Cdp.field "loaderId" p) in
        Hashtbl.replace t.loaded loader ();
        Option.iter (fun resolve -> Hashtbl.remove t.waiting loader; Eio.Promise.resolve resolve ()) (Hashtbl.find_opt t.waiting loader);
        if main p then over_with t
      end);
  Cdp.on page "Page.navigatedWithinDocument" (fun p -> if main p then over_with t);
  Cdp.on page "Page.frameNavigated" (fun p ->
      if Cdp.field "type" p = `String "BackForwardCacheRestore" then over_with t;
      match Cdp.path [ "frame"; "securityOrigin" ] p with
      | `String o when String.starts_with ~prefix:"http" o -> Hashtbl.replace home.origins o ()
      | _ -> ());
  Cdp.on page "Page.windowOpen" (fun p ->
      home.spoilt <- true;
      if Chrome.hides_tabs ~headed then Option.iter (fun arrived -> arrived (`Address (Cdp.string (Cdp.field "url" p)))) home.expecting);
  Cdp.on page "Page.javascriptDialogOpening" (answer t);
  Cdp.on page "Page.downloadWillBegin" (fun p -> Option.iter (fun f -> f "begin" p) t.downloading);
  Cdp.on page "Page.downloadProgress" (fun p -> Option.iter (fun f -> f "progress" p) t.downloading);
  Cdp.on page "Fetch.requestPaused" (intercepted t);
  let call name args () = Cdp.tell page name args in
  Eio.Fiber.all
    [ call "Runtime.enable" []; call "Page.enable" []; call "Page.setLifecycleEventsEnabled" [ ("enabled", `Bool true) ];
      (fun () -> before_load t page_script); call "Emulation.setFocusEmulationEnabled" [ ("enabled", `Bool true) ];
      (fun () -> resize t ~width:1280 ~height:800); (fun () -> surround t usual) ];
  t

(* A page is prepared the moment it appears: one that opens a window stands still until that may run. *)
let opening t ~prepare =
  let home = t.home and came = Eio.Stream.create max_int in
  let caught f x = match f x with y -> Ok y | exception (Eio.Cancel.Cancelled _ as e) -> raise e | exception e -> Error e in
  home.spoilt <- true;
  Context.expect home (function
    | `Address url -> Eio.Stream.add came (Ok (`Address url))
    | `Page (session, target) ->
      Eio.Stream.add came
        (caught (fun () -> let page = adopt ~headed:true home session target in prepare page; `Page page) ()));
  fun ~timeout ->
    Fun.protect ~finally:(fun () -> home.expecting <- None) @@ fun () ->
    awaited t timeout
      (fun () ->
        match Eio.Stream.take came with
        | Error e -> raise e
        | Ok (`Page page) ->
          (* the empty document of a window without an address was there before; a second time does nothing *)
          ignore (ask page (page_script ^ "true"));
          page
        | Ok (`Address url) ->
          home.expecting <- None;
          let page = create ~headed:false home in
          prepare page;
          ignore (navigate page ~url ~timeout);
          page)
      (fun () -> "no page was opened")

let sibling t =
  let s = t.open_another () in
  t.siblings <- s :: t.siblings;
  s

(* The browser asks no device for a page that it does not show, so this one goes on in a tab of its own. *)
let with_passkeys t ~verifies =
  t.home.spoilt <- true;
  let shown = create ~headed:true t.home and yes = `Bool true in
  shown.open_another <- (fun () -> sibling t);
  resize shown ~width:(fst t.size) ~height:(snd t.size);
  Cdp.tell shown.page "WebAuthn.enable" [];
  ignore
    (Cdp.call shown.page "WebAuthn.addVirtualAuthenticator"
       [ ( "options",
           `Assoc
             [ ("protocol", str "ctap2"); ("transport", str "internal"); ("hasResidentKey", yes); ("hasUserVerification", `Bool verifies);
               ("isUserVerified", `Bool verifies); ("automaticPresenceSimulation", yes) ] ) ]);
  shown

let rec close_siblings t =
  let siblings = t.siblings in
  t.siblings <- [];
  List.iter dispose siblings

(* the page, those next to it, and everything they stored *)
and dispose t =
  close_siblings t;
  Context.dispose t.home

let wipe t =
  let origin o () = Cdp.tell t.page "Storage.clearDataForOrigin" [ ("origin", str o); ("storageTypes", str "all") ] in
  Eio.Fiber.all
    ((fun () -> ignore (Cdp.call t.home.browser "Storage.clearCookies" [ ("browserContextId", t.home.id) ]))
    :: (fun () -> Cdp.tell t.page "Network.clearBrowserCache" [])
    :: List.map origin (List.of_seq (Hashtbl.to_seq_keys t.home.origins)));
  Hashtbl.reset t.home.origins

(* A new tab in the same context, and nothing in it of what was before. The new one opens first, so that the process lives
   on; the wipe waits until the last one is gone, since it could still store something. *)
let renew last =
  let t = create ~headed:false last.home in
  close_siblings last;
  Context.close last.home (last.target, last.page);
  wipe t;
  t
