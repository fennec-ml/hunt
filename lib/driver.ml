(* what [Make]'s signature in the interface says *)
module type PAGE = sig
  type page
  val goto : ?host:string -> ?endpoint:string -> string -> page -> page
  val another : ?name:string -> page -> page
  val click : string -> page -> page
  val fill : string -> string -> page -> page
  val press : string -> string -> page -> page
  val upload : string -> filename:string -> ?content_type:string -> string -> page -> page
  val drag : string -> string -> page -> page
  val type_enter : string -> string -> page -> page
  val within : string -> (page -> 'a) -> page -> page
  val wait_up_to : float -> page -> page
  val wait_visible : string -> page -> page
  val wait_hidden : string -> page -> page
  val expect_visible : string -> page -> page
  val expect_hidden : string -> page -> page
  val expect_present : string -> page -> page
  val expect_detached : string -> page -> page
  val expect_text : string -> string -> page -> page
  val expect_value : string -> string -> page -> page
  val expect_checked : string -> page -> page
  val expect_unchecked : string -> page -> page
  val expect_attr : string -> string -> string -> page -> page
  val expect_count : string -> int -> page -> page
  val expect_url : string -> page -> page
  val expect_js : ?descr:string -> string -> page -> page
  val wait_for : ?descr:string -> string -> page -> page
  val read_text : string -> page -> string
  val read_count : string -> page -> int
  val read_value : string -> page -> string option
  val read_attr : string -> string -> page -> string option
  val read_url : page -> string
  val expect_no_errors : page -> page
  val expect_screenshot : ?selector:string -> ?tolerance:float -> string -> page -> page
  val resize : int -> int -> page -> page
  val at_time : string -> page -> page
  val eval : string -> page -> page
  val eval_get : string -> page -> string
end

module Make (B : Backend.S) = struct
  module Cond = Backend.Cond
  module Diag = Backend.Diag

  type backend = B.t

  type page = {
    backend : backend;
    now : unit -> float;        (* for per-step timing in the trace *)
    base_url : string;          (* prepended to a leading-'/' path in [goto] *)
    endpoints : (string * string) list; (* name→url of the app's forced endpoint ports, for [goto ~endpoint] *)
    scope : string;             (* selector prefix from enclosing [within] blocks *)
    who : string;               (* the user this page is in a multi-page test ([another]); "" = the first *)
    timeout : float;            (* per-step wait budget, seconds *)
    trace : Failure.step list ref; (* executed steps, most-recent first (reversed) *)
  }

  exception Step_failed

  let scoped p sel = if p.scope = "" then sel else p.scope ^ " " ^ sel
  (* labels quote selectors and clip long values, so a trace line stays one readable row *)
  let q s = "\"" ^ s ^ "\""
  let trunc n s = if String.length s <= n then s else String.sub s 0 (max 0 (n - 1)) ^ "..."

  let set_head p f = match !(p.trace) with hd :: tl -> p.trace := f hd :: tl | [] -> ()

  (* run one step: append a Running entry, time it, mark Ok or Failed(+diag) — on failure,
     short-circuit the pipe. [run] returns the backend's (unit, Diag) result. *)
  let record p ?cond ~label (run : unit -> (unit, Diag.t) result) : page =
    let label = if p.who = "" then label else p.who ^ " › " ^ label in
    let idx = List.length !(p.trace) + 1 in
    p.trace := { Failure.index = idx; label; status = Failure.Running; ms = 0.0 } :: !(p.trace);
    let t0 = p.now () in
    match run () with
    | Ok () -> set_head p (fun s -> { s with Failure.status = Failure.Ok; ms = (p.now () -. t0) *. 1000.0 }); p
    | Error d -> set_head p (fun s -> { s with Failure.status = Failure.Failed (cond, d); ms = (p.now () -. t0) *. 1000.0 }); raise Step_failed

  let wait_cond p ?cond ~label c = record p ?cond:(Some (match cond with Some x -> x | None -> c)) ~label (fun () -> B.wait p.backend c ~timeout:p.timeout)

  (* ---- navigation ---- *)

  (* another name for the same server: the hostname in the address, the port kept *)
  let with_host base host = let u = Url.parse base in Url.origin { u with host } ^ u.path

  let another ?(name = "page 2") p =
    let made = ref None in
    let p' = { p with who = name; scope = "" } in
    ignore
      (record p' ~label:"another page" (fun () ->
           match B.sibling p.backend with
           | b -> made := Some b; Ok ()
           | exception e -> Error (Diag.make (Diag.Backend_error (Printexc.to_string e)))));
    match !made with Some backend -> { p' with backend } | None -> raise Step_failed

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

  (* ---- actions: wait for the precondition, then act (both inside one trace step) ---- *)
  let click sel p =
    let s = scoped p sel in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "click %s" (q s)) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Ok () -> B.click p.backend ~selector:s; Ok ()
        | Error _ as e -> e)
  let fill sel v p =
    let s = scoped p sel in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "fill %s %s" (q s) (q (trunc 40 v))) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Ok () -> B.fill p.backend ~selector:s ~value:v
        | Error _ as e -> e)
  let press sel key p =
    let s = scoped p sel in
    record p ~cond:(Cond.Present s) ~label:(Printf.sprintf "press %s %s" (q s) (q key)) (fun () ->
        match B.wait p.backend (Cond.Present s) ~timeout:p.timeout with
        | Ok () -> B.press p.backend ~selector:s ~key; Ok ()
        | Error _ as e -> e)
  let upload sel ~filename ?(content_type = "application/octet-stream") data p =
    let s = scoped p sel in
    record p ~cond:(Cond.Present s)
      ~label:(Printf.sprintf "upload %s %s (%d bytes)" (q s) (q filename) (String.length data)) (fun () ->
        match B.wait p.backend (Cond.Present s) ~timeout:p.timeout with
        | Ok () -> B.upload p.backend ~selector:s ~filename ~content_type ~data; Ok ()
        | Error _ as e -> e)
  let drag src dst p =
    let s = scoped p src and d = scoped p dst in
    record p ~cond:(Cond.Actionable s) ~label:(Printf.sprintf "drag %s onto %s" (q s) (q d)) (fun () ->
        match B.wait p.backend (Cond.Actionable s) ~timeout:p.timeout with
        | Error _ as e -> e
        | Ok () -> (
          match B.wait p.backend (Cond.Visible d) ~timeout:p.timeout with
          | Ok () -> B.drag p.backend ~source:s ~target:d; Ok ()
          | Error _ as e -> e))
  let type_enter sel v p = p |> fill sel v |> press sel "Enter"

  (* ---- scoping ---- *)
  let within sel f p = ignore (f { p with scope = scoped p sel }); p

  (* ---- waits / web-first assertions ---- *)
  let wait_up_to timeout p = { p with timeout }
  let wait_visible sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_visible %s" (q s)) (Cond.Visible s)
  let wait_hidden sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "wait_hidden %s" (q s)) (Cond.Hidden s)
  let expect_visible = wait_visible
  let expect_hidden = wait_hidden
  let expect_present sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_present %s" (q s)) (Cond.Present s)
  let expect_detached sel p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_detached %s" (q s)) (Cond.Detached s)
  let expect_text sel t p = let s = scoped p sel in wait_cond p ~label:(Printf.sprintf "expect_text %s %s" (q s) (q (trunc 40 t))) (Cond.Text (s, t))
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
  let read_count sel p = B.read_count p.backend ~selector:(scoped p sel)
  let read_value sel p = B.read_value p.backend ~selector:(scoped p sel)
  let read_attr sel name p = B.read_attr p.backend ~selector:(scoped p sel) ~name
  let read_url p = B.current_url p.backend

  let expect_no_errors p = wait_cond p ~label:"expect_no_errors" Cond.No_errors

  (* ---- pictures ---- *)
  let resize width height p = record p ~label:(Printf.sprintf "resize %d %d" width height) (fun () -> B.resize p.backend ~width ~height; Ok ())
  let at_time time p = record p ~label:(Printf.sprintf "at_time %s" (q time)) (fun () -> B.at_time p.backend time)

  let expect_screenshot ?selector ?(tolerance = 0.) name p =
    let selector = match selector, p.scope with None, "" -> None | None, scope -> Some scope | Some s, _ -> Some (scoped p s) in
    record p ~label:(Printf.sprintf "expect_screenshot %s" (q name)) (fun () ->
        let ready = match selector with None -> Ok () | Some s -> B.wait p.backend (Cond.Visible s) ~timeout:p.timeout in
        Result.bind ready (fun () ->
            Picture.judge ~name ~tolerance ~take:(fun () -> B.picture p.backend ~selector ~timeout:p.timeout) ~differ:(B.picture_difference p.backend)
            |> Result.map_error (fun m -> Diag.make ~selector (Diag.Picture m))))

  (* ---- escape hatches (best-effort; for assertions on JS use expect_js) ---- *)
  let eval js p = ignore (B.eval p.backend js); p
  let eval_get js p = B.eval p.backend js

  let page ~backend ~now ?(base_url = "") ?(endpoints = []) ~timeout () =
    { backend; now; base_url; endpoints; scope = ""; who = ""; timeout; trace = ref [] }

  let backend p = p.backend
  let trace p = List.rev !(p.trace)
end
