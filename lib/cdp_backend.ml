(* The page backend over a real browser. A test's page is a new tab in a browser context nobody else uses meanwhile, so
   nothing is shared between tests. What happens inside the page is page.js. *)

module J = Yojson.Safe
module Cond = Backend.Cond
module Diag = Backend.Diag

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
    mutable spoilt : bool;
  }

  let create browser =
    { browser; id = Cdp.field "browserContextId" (Cdp.call browser "Target.createBrowserContext" []); origins = Hashtbl.create 4; spoilt = false }

  let dispose c = ignore (Cdp.call c.browser "Target.disposeBrowserContext" [ ("browserContextId", c.id) ])
end

type t = {
  page : Cdp.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  target : string;
  mutable context : int option;  (* the main frame's current script context; None while a navigation replaces it *)
  arrived : Eio.Condition.t;  (* a context did *)
  loaded : (string, unit) Hashtbl.t;  (* loader ids whose load event fired *)
  waiting : (string, unit Eio.Promise.u) Hashtbl.t;
  home : Context.t;
  mutable siblings : t list;
  open_another : unit -> t;
}

let failed reason = Error (Diag.make reason)
let str s : J.t = `String s

(* ── calling into the page ── *)

let await_context t =
  let rec wait () = match t.context with Some c -> c | None -> Eio.Condition.await_no_mutex t.arrived; wait () in
  match Eio.Time.with_timeout t.clock 5. (fun () -> Ok (wait ())) with
  | Ok c -> c
  | Error `Timeout -> Cdp.fail "the page has no script context (is it still loading?)"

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
let read_count t ~selector = Cdp.int (ask t (js "count" [ str selector ]))
let current_url t = Option.value (text_of (ask t "location.pathname+location.search")) ~default:""
let eval t expr = match ask t expr with `String s -> s | `Null -> "" | v -> J.to_string v

(* ── acting; the step has waited for the element ── *)

let click t ~selector = ignore (act t (js "click" [ str selector ]))

let fill t ~selector ~value =
  match Cdp.field "options" (act t (js "fill" [ str selector; str value ])) with
  | `List options -> Error (Diag.make ~selector:(Some selector) (No_option (value, List.filter_map text_of options)))
  | _ -> Ok ()

let upload t ~selector ~filename ~content_type ~data =
  ignore (act t (js "upload" [ str selector; str filename; str content_type; str (Base64.encode_string data) ]))

let drag t ~source ~target = ignore (act t (js "drag" [ str source; str target ]))

(* key -> code, virtual key code, the text it types *)
let key_of = function
  | "Enter" -> ("Enter", 13, "\r") | "Tab" -> ("Tab", 9, "") | "Escape" -> ("Escape", 27, "") | " " | "Space" -> ("Space", 32, " ")
  | "Backspace" -> ("Backspace", 8, "") | "Delete" -> ("Delete", 46, "") | "ArrowUp" -> ("ArrowUp", 38, "") | "ArrowDown" -> ("ArrowDown", 40, "")
  | "ArrowLeft" -> ("ArrowLeft", 37, "") | "ArrowRight" -> ("ArrowRight", 39, "") | "Home" -> ("Home", 36, "") | "End" -> ("End", 35, "")
  | "PageUp" -> ("PageUp", 33, "") | "PageDown" -> ("PageDown", 34, "")
  | k when String.length k = 1 -> (
    match Char.uppercase_ascii k.[0] with
    | 'A' .. 'Z' as c -> (Printf.sprintf "Key%c" c, Char.code c, k)
    | '0' .. '9' as c -> (Printf.sprintf "Digit%c" c, Char.code c, k)
    | _ -> ("", 0, k))
  | k -> (k, 0, "")

(* through the browser's own input, so that a key does what it does for a person: Enter submits, Space toggles *)
let press t ~selector ~key =
  ignore (act t (js "focus" [ str selector ]));
  let code, virtual_key, text = key_of key in
  let send kind more =
    ignore
      (Cdp.call t.page "Input.dispatchKeyEvent"
         ([ ("type", str kind); ("key", str (if key = "Space" then " " else key)); ("code", str code); ("windowsVirtualKeyCode", `Int virtual_key) ] @ more))
  in
  if text = "" then send "rawKeyDown" [] else send "keyDown" [ ("text", str text); ("unmodifiedText", str text) ];
  send "keyUp" []

(* ── waiting ── *)

let spec (c : Cond.t) : J.t =
  let is kind sel rest = `Assoc (("kind", str kind) :: ("sel", str sel) :: rest) in
  match c with
  | Visible s -> is "visible" s [] | Hidden s -> is "hidden" s [] | Present s -> is "present" s [] | Detached s -> is "detached" s []
  | Text (s, t) -> is "text" s [ ("arg", str t) ] | Value (s, v) -> is "value" s [ ("arg", str v) ]
  | Checked (s, b) -> is "checked" s [ ("arg", `Bool b) ] | Attr (s, n, v) -> is "attr" s [ ("arg", str n); ("arg2", str v) ]
  | Count (s, n) -> is "count" s [ ("arg", `Int n) ] | Url u -> is "url" u [] | Actionable s -> is "actionable" s []
  | Js e -> is "js" e [] | No_errors -> is "quiet" "" []

let reason name (arg : J.t) : Diag.reason =
  let s = Option.value (text_of arg) ~default:"" in
  let n = Option.value (int_of_string_opt s) ~default:0 in
  match name with
  | "no_match" -> No_match | "hidden_display" -> Hidden_display s | "hidden_visibility" -> Hidden_visibility s | "hidden_opacity" -> Hidden_opacity
  | "zero_size" -> Zero_size | "disabled" -> Disabled | "covered" -> Covered s | "not_hit_testable" -> Not_hit_testable
  | "still_visible" -> Still_visible | "still_present" -> Still_present n | "wrong_count" -> Wrong_count n | "text_mismatch" -> Text_mismatch s
  | "value_mismatch" -> Value_mismatch (text_of arg) | "checked_mismatch" -> Checked_mismatch (s = "true") | "attr_absent" -> Attr_absent
  | "attr_mismatch" -> Attr_mismatch s | "url_mismatch" -> Url_mismatch s | "js_false" -> Js_false | "js_threw" -> Js_threw s | "logged" -> Logged
  | other -> Unknown other

let diag selector j =
  let list name read = match Cdp.field name j with `List l -> List.filter_map read l | _ -> [] in
  let string name = Option.value (text_of (Cdp.field name j)) ~default:"" in
  Diag.make ~selector ~matched:(Cdp.int (Cdp.field "matched" j)) ~outer_html:(text_of (Cdp.field "outerHtml" j))
    ~probe:(list "probe" (function `List [ `String p; `Bool b ] -> Some (p, b) | _ -> None))
    ~url:(string "url") ~ready:(string "ready") ~logs:(list "logs" text_of)
    (reason (string "reason") (Cdp.field "arg" j))

let wait t cond ~timeout =
  let deadline = Eio.Time.now t.clock +. timeout in
  (* the page's own timer ends the wait, since it can say why; this side's limit is for a page that no longer answers *)
  let expr = Printf.sprintf "__hunt.wait(%s,%d)" (J.to_string (spec cond)) (int_of_float (Float.max 0. (deadline -. Eio.Time.now t.clock) *. 1000.)) in
  match ask ~timeout:(timeout +. 5.) t expr with
  | r -> if Cdp.field "ok" r = `Bool true then Ok () else Error (diag (Cond.selector cond) (Cdp.field "diag" r))
  | exception Cdp.Protocol_error m -> failed (Backend_error m)

(* ── navigating: over when the load event of this very navigation fires, known by its loader id ── *)

let navigate t ~url ~timeout =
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
        match Eio.Time.with_timeout t.clock timeout (fun () -> Ok (Eio.Promise.await loaded)) with
        | Ok () -> Ok ()
        | Error `Timeout -> Hashtbl.remove t.waiting loader; failed Nav_timeout
      end
    | _ -> Ok () (* the same document: only the #fragment changed *))

(* ── the window ── *)

let resize t ~width ~height =
  ignore
    (Cdp.call t.page "Emulation.setDeviceMetricsOverride"
       [ ("width", `Int width); ("height", `Int height); ("deviceScaleFactor", `Int 1); ("mobile", `Bool false) ])

let on_new_document t source = ignore (Cdp.call t.page "Page.addScriptToEvaluateOnNewDocument" [ ("source", str source) ])

let at_time t time =
  match ask t (Printf.sprintf "new Date(%s).getTime()" (J.to_string (str time))) with
  | (`Int _ | `Float _ | `Intlit _) as ms ->
    on_new_document t
      (Printf.sprintf
         "(() => { const Real = Date, now = %s; window.Date = class Date extends Real { constructor(...a) { super(...(a.length ? a : [now])); } static now() { return now; } }; })()"
         (J.to_string ms));
    Ok ()
  | _ -> failed (Unknown (Printf.sprintf "%S is not a time; write it like 2026-01-02T09:00:00Z" time))

let capture t clip =
  let clip = match clip with `Null -> [] | c -> [ ("clip", c); ("captureBeyondViewport", `Bool true) ] in
  match Cdp.field "data" (Cdp.call t.page "Page.captureScreenshot" clip) with
  | `String s -> Base64.decode_exn s
  | _ -> Cdp.fail "no screenshot"

(* the page is about to go, or is already broken: a picture is a bonus *)
let screenshot t = try Some (capture t `Null) with Cdp.Protocol_error _ -> None

let picture t ~selector ~timeout =
  let deadline = Eio.Time.now t.clock +. timeout in
  let take () = capture t (ask t (js "still" [ (match selector with Some s -> str s | None -> `Null) ])) in
  let rec settle before =
    let now = take () in
    if String.equal before now then Ok now
    else if Eio.Time.now t.clock > deadline then Error (Printf.sprintf "the page kept changing for %.0f s; there is no picture to compare" timeout)
    else (Eio.Time.sleep t.clock 0.03; settle now)
  in
  match settle (take ()) with
  | r -> ignore (ask t (js "moving" [])); r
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

let rec create ~headed (home : Context.t) =
  let target =
    (* a hidden tab costs a third of one with a window, and is no different to its page *)
    Cdp.string
      (Cdp.field "targetId"
         (Cdp.call home.browser "Target.createTarget" [ ("url", str "about:blank"); ("browserContextId", home.id); ("hidden", `Bool (not headed)) ]))
  in
  let page = Cdp.attach home.browser target in
  let t =
    { page; clock = page.connection.clock; target; context = None; arrived = Eio.Condition.create (); loaded = Hashtbl.create 8;
      waiting = Hashtbl.create 8; home; siblings = []; open_another = (fun () -> create ~headed (Context.create home.browser)) }
  in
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
        Option.iter (fun resolve -> Hashtbl.remove t.waiting loader; Eio.Promise.resolve resolve ()) (Hashtbl.find_opt t.waiting loader)
      end);
  Cdp.on page "Page.frameNavigated" (fun p ->
      match Cdp.path [ "frame"; "securityOrigin" ] p with
      | `String o when String.starts_with ~prefix:"http" o -> Hashtbl.replace home.origins o ()
      | _ -> ());
  Cdp.on page "Page.windowOpen" (fun _ -> home.spoilt <- true);
  let call name args () = ignore (Cdp.call page name args) in
  Eio.Fiber.all
    [ call "Runtime.enable" []; call "Page.enable" []; call "Page.setLifecycleEventsEnabled" [ ("enabled", `Bool true) ];
      (fun () -> on_new_document t Page_script.source); call "Emulation.setFocusEmulationEnabled" [ ("enabled", `Bool true) ];
      (fun () -> resize t ~width:1280 ~height:800) ];
  t

let sibling t =
  let s = t.open_another () in
  t.siblings <- s :: t.siblings;
  s

let rec close_siblings t =
  let siblings = t.siblings in
  t.siblings <- [];
  List.iter dispose siblings

(* the page, those next to it, and everything they stored *)
and dispose t =
  close_siblings t;
  Context.dispose t.home

let wipe t =
  let origin o () = ignore (Cdp.call t.page "Storage.clearDataForOrigin" [ ("origin", str o); ("storageTypes", str "all") ]) in
  Eio.Fiber.all
    ((fun () -> ignore (Cdp.call t.home.browser "Storage.clearCookies" [ ("browserContextId", t.home.id) ]))
    :: (fun () -> ignore (Cdp.call t.page "Network.clearBrowserCache" []))
    :: List.map origin (List.of_seq (Hashtbl.to_seq_keys t.home.origins)));
  Hashtbl.reset t.home.origins

(* A new tab in the same context, and nothing in it of what was before. The new one opens first, so that the process lives
   on; the wipe waits until the last one is gone, since it could still store something. *)
let renew last =
  let t = create ~headed:false last.home in
  close_siblings last;
  ignore (Cdp.call last.home.browser "Target.closeTarget" [ ("targetId", str last.target) ]);
  (match Eio.Time.with_timeout last.clock 5. (fun () -> Ok (Cdp.await_over last.page)) with
   | Ok () -> ()
   | Error `Timeout -> Cdp.fail "the last test's page does not close");
  wipe t;
  t
