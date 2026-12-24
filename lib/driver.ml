module Make (B : Backend.S) = struct
  module Cond = Backend.Cond
  module Diag = Backend.Diag
  module Action = Backend.Action

  type file = Action.file = { filename : string; content_type : string; data : string }

  type page = {
    backend : B.t;
    now : unit -> float;        (* for per-step timing in the trace *)
    base_url : string;          (* prepended to a leading-'/' path in [goto] *)
    endpoints : (string * string) list; (* name→url of the app's forced endpoint ports, for [goto ~endpoint] *)
    scope : string;             (* selector prefix from enclosing [within] blocks *)
    who : string;               (* the user this page is in a multi-page test ([another]); "" = the first *)
    timeout : float;            (* per-step wait budget, seconds *)
    pictures : string option;   (* the folder for [picture] *)
    app_clock : Backend.app_clock option; (* the app's time, if it has one of its own: its pages' too *)
    prepare : page -> page;     (* what every page starts with *)
    trace : Failure.step list ref; (* executed steps, most-recent first (reversed) *)
  }

  exception Step_failed

  let scoped p sel = if p.scope = "" then sel else p.scope ^ " >> " ^ sel
  (* labels quote selectors and clip long values, so a trace line stays one readable row *)
  let q s = "\"" ^ s ^ "\""
  let trunc n s = if String.length s <= n then s else String.sub s 0 (max 0 (n - 1)) ^ "..."

  let set_head p f = match !(p.trace) with hd :: tl -> p.trace := f hd :: tl | [] -> ()

  (* run one step: append a Running entry, time it, mark Ok or Failed(+diag) — on failure,
     short-circuit the pipe. [run] returns the backend's (unit, Diag) result. *)
  let record p ?cond ~label (run : unit -> (unit, Diag.t) result) : page =
    let label = if p.who = "" then label else p.who ^ " › " ^ label in
    let idx = List.length !(p.trace) + 1 in
    p.trace := { Failure.index = idx; label; status = Failure.Running; ms = 0.0; notes = [] } :: !(p.trace);
    let t0 = p.now () in
    let ended status = set_head p (fun s -> { s with Failure.status; ms = (p.now () -. t0) *. 1000.0; notes = B.notes p.backend }) in
    match run () with
    | Ok () -> ended Failure.Ok; p
    | Error d -> ended (Failure.Failed (cond, d)); raise Step_failed

  let wait_cond p ~label c = record p ~cond:c ~label (fun () -> B.wait p.backend c ~timeout:p.timeout)

  (* ---- navigation ---- *)

  (* another name for the same server: the hostname in the address, the port kept *)
  let with_host base host = let u = Url.parse base in Url.origin { u with host } ^ u.path

  (* a step that makes something *)
  let making p ~label f =
    let made = ref None in
    ignore (record p ~label (fun () -> Result.map (fun x -> made := Some x) (f ())));
    Option.get !made

  (* the steps every page starts with are in the report only if one fails *)
  let prepared p =
    let before = !(p.trace) in
    Option.iter (fun (c : Backend.app_clock) -> B.move_clock p.backend (c.ahead ())) p.app_clock;
    let p' = p.prepare p in
    p.trace := before;
    { p' with who = p.who; scope = p.scope }

  let another ?(name = "page 2") p =
    let p' = { p with who = name; scope = "" } in
    prepared { p' with backend = making p' ~label:"another page" (fun () -> match B.sibling p.backend with
        | b -> Ok b
        | exception Cdp.Protocol_error e -> Error (Diag.make (Backend_error e))) }

  let move name how p = record p ~label:name (fun () -> B.move p.backend how ~timeout:p.timeout)
  let reload p = move "reload" `Reload p
  let back p = move "back" `Back p
  let forward p = move "forward" `Forward p

  let opened_by ?(name = "new page") step p =
    let p' = { p with who = name; scope = "" } in
    let came = B.opening p.backend ~prepare:(fun backend -> ignore (prepared { p' with backend })) in
    ignore (step p);
    { p' with backend = making p' ~label:"opens" (fun () -> came ~timeout:p.timeout) }

  let downloaded_by step p =
    let came = B.downloading p.backend in
    ignore (step p);
    making p ~label:"the download" (fun () -> came ~timeout:p.timeout)

  let answering p label yes text = record p ~label (fun () -> B.answer_dialogs p.backend ~yes ~text; Ok ())
  let accept_dialogs ?(typing = "") p = answering p "accept_dialogs" true typing
  let dismiss_dialogs p = answering p "dismiss_dialogs" false ""
  let expect_dialog text p = record p ~label:(Printf.sprintf "expect_dialog %s" (q (trunc 40 text))) (fun () -> B.dialog p.backend text ~timeout:p.timeout)

  let goto ?host ?endpoint path p =
    (* resolve the base: [~endpoint] names a target port (via the shared resolver, which owns the
       unknown-name diagnostic); else the page's base_url. [~host] then rewrites its hostname. *)
    match (match endpoint with None -> Ok p.base_url | Some name -> App.endpoint p.endpoints name) with
    | Error msg ->
      record p ~label:(Printf.sprintf "goto ~endpoint:%s %s" (q (Option.value endpoint ~default:"")) (q path))
        (fun () -> Error (Diag.make (Diag.Backend_error msg)))
    | Ok eb ->
      let base = match host with None -> eb | Some h -> with_host eb h in
      let relative = String.length path > 0 && path.[0] = '/' in
      let url = if relative then base ^ path else path in
      let shown = match (endpoint, host) with Some e, _ -> "@" ^ e ^ path | None, Some h -> h ^ path | None, None -> path in
      record p ~label:(Printf.sprintf "goto %s" (q shown)) (fun () ->
          if relative && base = "" then
            Error (Diag.make (Diag.Nav_error (Printf.sprintf "no app to open it on: give the runner one, Hunt.main ~app:(Hunt.App.command ...) (), or set %s" App.env_url)))
          else B.navigate p.backend ~url ~timeout:p.timeout)

  (* ---- actions ---- *)
  let act p sel ?label action =
    let s = scoped p sel in
    record p ~cond:(Action.needs s action) ~label:(match label with Some f -> f (q s) | None -> q s) (fun () -> B.act p.backend ~selector:s action ~timeout:p.timeout)

  let named name s = name ^ " " ^ s
  let click ?holding sel p =
    let with_key = match holding with Some k -> Printf.sprintf " ~holding:%s" (q k) | None -> "" in
    act p sel ~label:(named ("click" ^ with_key)) (Click { right = false; times = 1; holding })
  let double_click sel p = act p sel ~label:(named "double_click") (Click { right = false; times = 2; holding = None })
  let right_click sel p = act p sel ~label:(named "right_click") (Click { right = true; times = 1; holding = None })
  let hold sel steps p =
    let p' = act p sel ~label:(named "hold") Hold in
    Fun.protect ~finally:(fun () -> B.release p.backend) (fun () -> ignore (steps p'));
    p

  let hover sel p = act p sel ~label:(named "hover") Hover
  let check sel p = act p sel ~label:(named "check") (Check true)
  let uncheck sel p = act p sel ~label:(named "uncheck") (Check false)
  let focus sel p = act p sel ~label:(named "focus") Focus
  let blur sel p = act p sel ~label:(named "blur") Blur
  let scroll_to sel p = act p sel ~label:(named "scroll_to") Scroll
  let with_value name v s = Printf.sprintf "%s %s %s" name s (q (trunc 40 v))
  let fill sel v p = act p sel ~label:(with_value "fill" v) (Fill v)
  let type_text sel v p = act p sel ~label:(with_value "type_text" v) (Type v)
  let press sel key p = act p sel ~label:(with_value "press" key) (Press key)
  let upload_files sel files p =
    let files = List.map (fun (filename, content_type, data) -> { filename; content_type; data }) files in
    let size = List.fold_left (fun n f -> n + String.length f.data) 0 files in
    let label s = Printf.sprintf "upload %s %s (%d bytes)" s (String.concat " " (List.map (fun f -> q f.filename) files)) size in
    act p sel ~label (Upload files)
  let upload sel ~filename ?(content_type = "application/octet-stream") data p = upload_files sel [ (filename, content_type, data) ] p
  let drag src dst p = let d = scoped p dst in act p src ~label:(fun s -> Printf.sprintf "drag %s onto %s" s (q d)) (Drag d)
  let type_enter sel v p = p |> fill sel v |> press sel "Enter"
  let paste sel text p = act p sel ~label:(with_value "paste" text) (Paste text)

  (* ---- scoping ---- *)
  let within sel f p = ignore (f { p with scope = scoped p sel }); p

  (* ---- what depends on when ---- *)
  let unanswered ?only steps p =
    let p = record p ~label:(match only with Some s -> "unanswered " ^ q s | None -> "unanswered") (fun () -> B.hold_back p.backend only; Ok ()) in
    Fun.protect ~finally:(fun () -> B.answer_again p.backend) (fun () -> steps p)

  (* tries that came to nothing are not in the report *)
  let repeat step ~until p =
    let before = !(p.trace) and limit = Limit.start p.timeout in
    let rec go patience =
      p.trace := before;
      match until { (step p) with timeout = Float.min patience p.timeout } with
      | p' -> { p' with timeout = p.timeout }
      | exception Step_failed when not (Limit.over limit) -> go (patience *. 1.5)
    in
    go 0.2

  (* ---- waits / web-first assertions ---- *)
  let wait_up_to timeout p = { p with timeout }
  let wait_visible sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_visible %s" (q s)) (Cond.Visible s)
  let wait_hidden sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_hidden %s" (q s)) (Cond.Hidden s)
  let expect_visible = wait_visible
  let expect_hidden = wait_hidden
  let expect_present sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_present %s" (q s)) (Cond.Present s)
  let expect_detached sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_detached %s" (q s)) (Cond.Detached s)
  let expect_text sel t p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_text %s %s" (q s) (q (trunc 40 t))) (Cond.Text (s, t))
  let on name sel ?(more = "") make p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "%s %s%s" name (q s) more) (make s)
  let expect_text_is sel t p = on "expect_text_is" sel ~more:(" " ^ q (trunc 40 t)) (fun s -> Text_is (s, t)) p
  let expect_no_text sel t p = on "expect_no_text" sel ~more:(" " ^ q (trunc 40 t)) (fun s -> Text_not (s, t)) p
  let expect_texts sel l p = on "expect_texts" sel ~more:(Printf.sprintf " [ %s ]" (trunc 60 (String.concat "; " (List.map q l)))) (fun s -> Texts (s, l)) p
  let expect_enabled sel p = on "expect_enabled" sel (fun s -> Enabled (s, true)) p
  let expect_disabled sel p = on "expect_disabled" sel (fun s -> Enabled (s, false)) p
  let expect_focused sel p = on "expect_focused" sel (fun s -> Focused s) p
  let expect_in_view sel p = on "expect_in_view" sel (fun s -> In_view s) p
  let expect_style sel name v p = on "expect_style" sel ~more:(Printf.sprintf " %s: %s" name v) (fun s -> Style (s, name, v)) p
  let expect_fits p = wait_cond p ~label:(if p.scope = "" then "expect_fits" else "expect_fits " ^ q p.scope) (Fits p.scope)
  let expect_url_is url p = wait_cond p ~label:(Printf.sprintf "expect_url_is %s" (q url)) (Url_is url)
  let expect_value sel v p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_value %s %s" (q s) (q (trunc 40 v))) (Cond.Value (s, v))
  let expect_checked sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_checked %s" (q s)) (Cond.Checked (s, true))
  let expect_unchecked sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_unchecked %s" (q s)) (Cond.Checked (s, false))
  let expect_attr sel n v p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_attr %s [%s]=%s" (q s) n (q v)) (Cond.Attr (s, n, v))
  let expect_count sel n p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_count %s %d" (q s) n) (Cond.Count (s, n))
  let expect_url sub p = wait_cond p ~label:(Printf.sprintf "expect_url %s" (q sub)) (Cond.Url sub)
  let expect_js ?(descr = "expect_js") expr p = wait_cond p ~label:(Printf.sprintf "%s %s" descr (q (trunc 50 expr))) (Cond.Js expr)
  let wait_for ?(descr = "wait_for") expr p = wait_cond p ~label:(Printf.sprintf "%s %s" descr (q (trunc 50 expr))) (Cond.Js expr)

  (* ---- reads (terminal in a pipe) ---- *)
  let read_text sel p =
    let s = scoped p sel in
    ignore (wait_cond p ~label:(Printf.sprintf "read_text %s" (q s)) (Cond.Present s));
    Option.value ~default:"" (B.read_text p.backend ~selector:s)
  let is_visible sel p = Result.is_ok (B.wait p.backend (Visible (scoped p sel)) ~timeout:0.)
  let read_texts sel p = B.read_texts p.backend ~selector:(scoped p sel)
  let read_count sel p = B.read_count p.backend ~selector:(scoped p sel)
  let read_value sel p = B.read_value p.backend ~selector:(scoped p sel)
  let read_attr sel name p = B.read_attr p.backend ~selector:(scoped p sel) ~name
  let read_sent text p = List.filter (fun m -> Hunt_unit.contains m text) (B.sent p.backend)
  let read_clipboard p = B.clipboard p.backend
  let read_url p = B.current_url p.backend

  (* what was logged stays logged: nothing to wait for *)
  let expect_no_errors p = ignore (wait_cond { p with timeout = 0. } ~label:"expect_no_errors" No_errors); p

  (* ---- pictures ---- *)
  let resize width height p = record p ~label:(Printf.sprintf "resize %d %d" width height) (fun () -> B.resize p.backend ~width ~height; Ok ())
  let at_time time p = record p ~label:(Printf.sprintf "at_time %s" (q time)) (fun () -> B.at_time p.backend time)

  let advance seconds p = record p ~label:(Printf.sprintf "advance %g" seconds) (fun () -> Option.iter (fun (c : Backend.app_clock) -> c.advance seconds) p.app_clock; B.advance p.backend seconds)

  let surroundings ?dark ?reduced_motion ?print ?mobile ?offline ?hidden ?locale ?timezone ?location ?(allow = []) p =
    record p ~label:"surroundings" (fun () ->
        B.surround p.backend { dark; reduced_motion; print; mobile; offline; hidden; locale; timezone; location; allow };
        Ok ())

  let passkeys ?(verifies = true) p = prepared { p with backend = making p ~label:"passkeys" (fun () -> Ok (B.with_passkeys p.backend ~verifies)) }

  let intercept address answer p =
    let full = if String.starts_with ~prefix:"/" address then Url.origin (Url.parse p.base_url) ^ address else address in
    record p ~label:(Printf.sprintf "intercept %s" (q address)) (fun () -> B.intercept p.backend full answer; Ok ())

  let read_cookie name p = B.cookie p.backend name
  let set_cookie name value p = record p ~label:(Printf.sprintf "set_cookie %s" (q name)) (fun () -> B.set_cookie p.backend ~url:p.base_url name value; Ok ())

  (* by app and name; the first to come does the steps while the others wait. If they fail, the next one tries. *)
  let sessions : (string * string, Eio.Mutex.t * B.session option ref) Hashtbl.t = Hashtbl.create 8

  let remembered name steps p =
    let key = (p.base_url, name) in
    let turn, known = match Hashtbl.find_opt sessions key with Some s -> s | None -> let s = (Eio.Mutex.create (), ref None) in Hashtbl.replace sessions key s; s in
    let first = Eio.Mutex.use_ro turn (fun () ->
        match !known with
        | Some _ -> None
        | None -> let p' = steps p in known := Some (B.session p'.backend); Some { p' with scope = p.scope })
    in
    match first, !known with
    | Some p', _ -> p'
    | None, Some s -> record p ~label:(Printf.sprintf "remembered %s" (q name)) (fun () -> B.resume p.backend s ~timeout:p.timeout)
    | None, None -> assert false

  let taking p ~label ~selector f =
    let selector = match selector, p.scope with None, "" -> None | None, scope -> Some scope | Some s, _ -> Some (scoped p s) in
    record p ~label (fun () ->
        let ready = match selector with None -> Ok () | Some s -> B.wait p.backend (Cond.Visible s) ~timeout:p.timeout in
        Result.bind ready (fun () -> f selector |> Result.map_error (fun m -> Diag.make ~selector (Diag.Picture m))))

  let expect_screenshot ?selector ?(full = false) ?hiding ?(tolerance = 0.) name p =
    taking p ~label:(Printf.sprintf "expect_screenshot %s" (q name)) ~selector (fun selector ->
        Picture.judge ~name ~tolerance ~take:(fun () -> B.picture p.backend ~selector ~full ~hiding ~timeout:p.timeout) ~differ:(B.picture_difference p.backend))

  let picture ?selector ?(full = false) name p =
    match p.pictures with
    | None -> p
    | Some dir ->
      taking p ~label:(Printf.sprintf "picture %s" (q name)) ~selector (fun selector ->
          Result.bind (B.picture p.backend ~selector ~full ~hiding:None ~timeout:p.timeout) (fun png -> Result.map ignore (Picture.save ~dir ~name png)))

  (* ---- escape hatches (best-effort; for assertions on JS use expect_js) ---- *)
  let before_load js p = record p ~label:(Printf.sprintf "before_load %s" (q (trunc 40 js))) (fun () -> B.before_load p.backend js; Ok ())
  let eval js p = ignore (B.eval p.backend js); p
  let eval_get js p = B.eval p.backend js

  let page ?(trace = ref []) ~backend ~now ?(base_url = "") ?(endpoints = []) ?pictures ?app_clock ?(prepare = Fun.id) ~timeout () =
    prepared { backend; now; base_url; endpoints; scope = ""; who = ""; timeout; trace; pictures; app_clock; prepare }

  let backend p = p.backend
  let trace p = List.rev !(p.trace)
end
