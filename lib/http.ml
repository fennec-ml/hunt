include Hunt_unit.Text
include Expect

(* ── the session: what a running suite's bare [get] and [post] refer to ──
   Kept per fiber, so suites, and the clients of a load run, go on side by side without seeing each other. *)

type exchange = { what : string; response : response; ms : float }

type client = { base : Url.t option; endpoint : string option; host : string option; headers : (string * string) list; mutable jar : Jar.t }

type session = {
  net : [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t;
  app : App.instance option;
  section : Reporter.section option;
  file : string;
  who : client;  (* cookies, and what every request of this client says *)
  mutable last : exchange option;
  mutable checks : int;
  mutable kept : (string * Http_client.kept) option;  (* a load client's connection *)
  keep : Eio.Switch.t option;
}

let key : session Eio.Fiber.key = Eio.Fiber.create_key ()

let current () = match Eio.Fiber.get key with s -> s | exception Effect.Unhandled _ -> None

let session () =
  match current () with
  | Some s -> s
  | None -> failwith "a request outside of a test: write it inside let%http \"...\" = fun () -> ..., or say where to with as_ (client ~at:\"http://...\" ())"

let anyone () = { base = None; endpoint = None; host = None; headers = []; jar = Jar.empty }

(* ── who is asking ── *)

let client ?at ?endpoint ?host ?(headers = []) () =
  let given = match current () with Some s -> s.who | None -> anyone () in
  let or_ a b = match a with None -> b | a -> a in
  { base = or_ (Option.map Url.parse at) given.base; endpoint = or_ endpoint (if at = None then given.endpoint else None); host = or_ host given.host;
    headers = headers @ List.filter (fun (k, _) -> Http_client.find k headers = None) given.headers; jar = Jar.empty }

let as_ who f =
  match current () with
  | Some s -> Eio.Fiber.with_binding key { s with who; last = None; kept = None } f
  | None ->
    Ambient.run (fun env ->
        let s = { net = Eio.Stdenv.net env; app = None; section = None; file = ""; who; last = None; checks = 0; kept = None; keep = None } in
        Eio.Fiber.with_binding key s f)

(* ── requests ── *)

(* what the app takes for now, in seconds since 1970 *)
let app_time s =
  match Option.bind s.app App.moved with Some by -> float_of_int (Hunt_unit.Moment.real_ns () + by) *. 1e-9 | None -> Unix.time ()

let advance seconds =
  match (session ()).app with
  | Some app -> App.advance app seconds
  | None -> failwith "no app whose clock could go on"

let encode_pairs pairs = String.concat "&" (List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v) pairs)

type part = { name : string; filename : string option; content_type : string option; content : string }

let field name value = { name; filename = None; content_type = None; content = value }
let file ~name ~filename ?content_type content = { name; filename = Some filename; content_type; content }

(* fixed, so a request is the same bytes every time *)
let boundary = "----HuntBoundaryZ9xK3mQ7vP1nT0"

let multipart_body parts =
  let b = Buffer.create 256 in
  let quoted s = String.concat "%22" (String.split_on_char '"' s) in
  List.iter
    (fun p ->
      Printf.bprintf b "--%s\r\nContent-Disposition: form-data; name=\"%s\"" boundary (quoted p.name);
      Option.iter (fun f -> Printf.bprintf b "; filename=\"%s\"" (quoted f)) p.filename;
      Option.iter (fun t -> Printf.bprintf b "\r\nContent-Type: %s" t) p.content_type;
      Printf.bprintf b "\r\n\r\n%s\r\n" p.content)
    parts;
  Printf.bprintf b "--%s--\r\n" boundary;
  Buffer.contents b

let encode_body ?json ?multipart ?form ?body () =
  let typed t b = (b, [ ("Content-Type", t) ]) in
  match json, multipart, form, body with
  | Some j, None, None, None -> typed "application/json" (Yojson.Safe.to_string j)
  | None, Some parts, None, None -> typed ("multipart/form-data; boundary=" ^ boundary) (multipart_body parts)
  | None, None, Some pairs, None -> typed "application/x-www-form-urlencoded" (encode_pairs pairs)
  | None, None, None, body -> (Option.value body ~default:"", [])
  | _ -> invalid_arg "a request has one body: ~json, ~form, ~multipart or ~body"

let absolute path = List.exists (fun prefix -> String.starts_with ~prefix path) [ "http://"; "https://"; "ws://"; "wss://" ]

let target s ?endpoint path : Url.t * string =
  match (if endpoint = None then s.who.endpoint else endpoint), s.app with
  | _ when endpoint = None && s.who.base <> None && not (absolute path) -> let u = Option.get s.who.base in (u, u.path ^ path)
  | _ when absolute path -> let u = Url.parse path in (u, if u.path = "" then "/" else u.path)
  | _, None ->
    failwith (Printf.sprintf "no app to send %s to. Name one with Hunt.app (Hunt.App.command ...), or set %s" path App.env_url)
  | None, Some app -> let u = App.url app in (u, u.path ^ path)
  | Some name, Some app -> ( match App.endpoint (App.endpoints app) name with Ok u -> let u = Url.parse u in (u, u.path ^ path) | Error m -> failwith m)

(* where a Location leads: a path, relative to the request's, or an address of its own *)
let redirected (url : Url.t) ~from location : Url.t * string =
  if absolute location then let u = Url.parse location in (u, if u.path = "" then "/" else u.path)
  else if String.starts_with ~prefix:"/" location then (url, location)
  else
    let base = match String.index_opt from '?' with Some i -> String.sub from 0 i | None -> from in
    if location = "" then (url, from)
    else if location.[0] = '?' then (url, base ^ location)
    else (url, String.sub base 0 (String.rindex base '/' + 1) ^ location)

let transport s (url : Url.t) ~meth ~path ~headers ~body =
  match s.keep with
  | None -> Http_client.request ~net:s.net url ~meth ~path ~headers ~body ()
  | Some sw ->
    let origin = Url.origin url in
    let fresh () = let k = Http_client.keep ~sw ~net:s.net url in s.kept <- Some (origin, k); k in
    let send k = Http_client.send_kept k ~meth ~path ~headers ~body in
    let answered (r, reusable) = if not reusable then s.kept <- None; r in
    (match s.kept with
     | Some (o, k) when o = origin -> ( try answered (send k) with End_of_file | Eio.Io _ -> answered (send (fresh ())))
     | _ -> answered (send (fresh ())))

let kept s = Jar.at ~now:(app_time s) s.who.jar
let cookies s = match kept s with [] -> [] | l -> [ ("Cookie", String.concat "; " (List.map (fun (k, v) -> k ^ "=" ^ v) l)) ]
let host_header = function Some h -> [ ("Host", h) ] | None -> []

let request meth ?(headers = []) ?host ?endpoint ?body ?(query = []) ?form ?json ?multipart ?(follow = false) ?(timeout = 10.) ?(expect = []) path =
  let s = session () in
  let url, path = target s ?endpoint path in
  let path = if query = [] then path else path ^ (if String.contains path '?' then "&" else "?") ^ encode_pairs query in
  let body, typed = encode_body ?json ?multipart ?form ?body () in
  let host = host_header (if host = None then s.who.host else host) in
  let headers = headers @ List.filter (fun (k, _) -> Http_client.find k headers = None) s.who.headers in
  let what = meth ^ " " ^ path in
  let once (url, path) ~meth ~headers ~body =
    let r =
      match Limit.within timeout (fun () -> transport s url ~meth ~path ~headers:(cookies s @ host @ headers) ~body) with
      | Ok r -> r
      | Error slow -> failwith (Printf.sprintf "%s: request timed out after %.1f s%s" what timeout slow)
      | exception Eio.Io (e, _) -> failwith (Printf.sprintf "%s: %s" what (Format.asprintf "%a" Eio.Exn.pp_err e))
      | exception End_of_file -> failwith (what ^ ": the connection closed without an answer")
    in
    s.who.jar <- Jar.after ~now:(app_time s) r.headers s.who.jar;
    r
  in
  let rec chase hops ((_, path) as at) (r : response) =
    match Http_client.find "location" r.headers with
    | Some location when follow && r.status / 100 = 3 && hops > 0 ->
      let next = redirected (fst at) ~from:path location in
      (* 307 and 308 repeat the request; the others are followed by a GET *)
      let again = r.status = 307 || r.status = 308 in
      chase (hops - 1) next
        (once next ~meth:(if again then meth else "GET") ~headers:(if again then typed @ headers else headers) ~body:(if again then body else ""))
    | _ -> r
  in
  let started = Hunt_unit.Moment.passed () in
  let response = chase 10 (url, path) (once (url, path) ~meth ~headers:(typed @ headers) ~body) in
  let ms = (Hunt_unit.Moment.passed () -. started) *. 1000. in
  s.last <- Some { what; response; ms };
  try List.iter (fun (a : assertion) -> a response) expect
  with Failure m -> failwith (Printf.sprintf "%s\nrequest: %s (%.0f ms)" m what ms)

let get = request "GET" ?body:None ?form:None ?json:None ?multipart:None
let head = request "HEAD" ?body:None ?form:None ?json:None ?multipart:None
let options = request "OPTIONS" ?body:None ?form:None ?json:None ?multipart:None
let post = request "POST"
let put = request "PUT"
let patch = request "PATCH"
let delete = request "DELETE"

(* ── the last response ── *)

let last () = match (session ()).last with Some l -> l | None -> failwith "no request was made yet"
let response () = (last ()).response
let response_body () = (response ()).body
let response_status () = (response ()).status
let elapsed_ms () = (last ()).ms
let header name = the_header name (response ())
let header_opt name = Http_client.find name (response ()).headers
let json () = parse_json (response ())
let json_path path = plain (at path (response ()))
let json_field name = match json () with `Assoc _ -> json_path name | _ -> failwith "the body is not a JSON object"
let cookie_opt name = List.assoc_opt name (kept (session ()))

let cookie name =
  match cookie_opt name with
  | Some v -> v
  | None -> failwith (Printf.sprintf "no cookie %S (there are: %s)" name (String.concat ", " (List.map fst (kept (session ())))))

let max_elapsed ms _ =
  let took = elapsed_ms () in
  if took > ms then begin
    let slowness = Limit.slowness () in
    if took > ms *. slowness then failwith (Printf.sprintf "took %.0f ms, over %.0f ms%s" took ms (Hunt_unit.Slowness.words slowness))
  end

let element selector = Expect.element selector (response ())
let elements selector = snd (Expect.elements selector (response ()))
let read_text selector = Html.text (element selector)
let read_texts selector = List.map Html.text (elements selector)
let read_attr selector name = List.assoc_opt name (element selector).attrs
let read_attrs selector name = List.filter_map (fun (e : Html.element) -> List.assoc_opt name e.attrs) (elements selector)
let read_count selector = List.length (elements selector)

let body_golden file r = try Hunt_unit.Golden.file file r.body with Hunt_unit.Golden.Mismatch _ as m -> failwith (Hunt_unit.describe m)

let hidden_opt name = List.assoc_opt name (Html.hidden (response_body ()))

let hidden name =
  match hidden_opt name with
  | Some v -> v
  | None -> failwith (Printf.sprintf "%s has no hidden input %S" (last ()).what name)

(* ── forms ── *)

let without_query path = match String.index_opt path '?' with Some i -> String.sub path 0 i | None -> path

(* the form these fields are for: the one that goes to [action], else the one with all of the fields. Of several, the
   page's own, the one that goes back to it. If that does not settle it either, a guess could log the session out. *)
let pick_form ?action ~page names (forms : Html.form list) =
  let fits (f : Html.form) = List.for_all (fun n -> List.mem n f.fields) names in
  let address (f : Html.form) = match f.action with None -> page | Some a when absolute a -> a | Some a -> snd (redirected (Url.parse "") ~from:page a) in
  let goes_to path f = without_query (address f) = path in
  (* one, or several that are the same to the server *)
  let only = function [] -> None | f :: others -> if List.for_all (fun other -> address other = address f) others then Some f else None in
  let which where forms =
    failwith (Printf.sprintf "%s has several forms %s; say which with ~action: %s" page where (String.concat ", " (List.sort_uniq compare (List.map address forms))))
  in
  match action with
  | Some wanted -> (
    match List.find_opt (fun (f : Html.form) -> f.action = action) forms with
    | Some it -> Some it
    (* what stands behind the "?" is often an id that no test knows, and then the page says it *)
    | None -> ( match List.filter (fun f -> goes_to wanted f && fits f) forms with [] -> None | several -> ( match only several with None -> which ("for " ^ wanted) several | it -> it)))
  | None -> (
    match List.filter fits forms with
    | [] -> None
    | fitting -> (
      let own = List.filter (goes_to (without_query page)) fitting in
      let first_of = List.find_map only [ fitting; own; List.filter (fun f -> not (String.contains (address f) '?')) own ] in
      match first_of with None -> which "this could be" fitting | it -> it))

let submit ?headers ?host ?endpoint ?action ?(files = []) ?follow ?timeout ?expect page fields =
  get ?headers ?host ?endpoint ?timeout page ~expect:[ status_2xx ];
  let html = response_body () in
  let names = List.map fst fields @ List.map (fun p -> p.name) files in
  let forms = Html.forms html in
  let form = pick_form ?action ~page names forms in
  if form = None && action = None then
    failwith
      (Printf.sprintf "%s has no form with the fields %s (%s)" page (String.concat ", " names)
         (match forms with [] -> "it has no form" | _ -> "it has: " ^ String.concat "; " (List.map (fun (f : Html.form) -> String.concat ", " f.fields) forms)));
  let hidden = match form with Some f -> f.hidden | None -> Html.hidden html in
  let fields = List.filter (fun (k, _) -> not (List.mem_assoc k fields)) hidden @ fields in
  let action = match form, action with Some { action = Some a; _ }, _ -> a | _, Some a -> a | _, None -> page in
  let action = if absolute action then action else snd (redirected (Url.parse "") ~from:page action) in
  let headers =
    let given = Option.value headers ~default:[] in
    let url, path = target (session ()) ?endpoint page in
    if Http_client.find "referer" given = None then ("Referer", Url.origin url ^ path) :: given else given
  in
  match files, form with
  | [], Some { meth = "GET"; _ } -> get ~headers ?host ?endpoint ?follow ?timeout ?expect action ~query:fields
  | [], _ -> post ~headers ?host ?endpoint ?follow ?timeout ?expect action ~form:fields
  | files, _ -> post ~headers ?host ?endpoint ?follow ?timeout ?expect action ~multipart:(List.map (fun (k, v) -> field k v) fields @ files)

(* ── WebSockets ── *)

let websocket ?(headers = []) ?host ?endpoint ?protocols path f =
  let s = session () in
  let url, path = target s ?endpoint path in
  Eio.Switch.run @@ fun sw ->
  let connect () = Websocket.connect ~sw ~net:s.net (Url.origin url ^ path) ~headers:(cookies s @ host_header (if host = None then s.who.host else host) @ headers @ s.who.headers) ?protocols in
  let socket = try connect () with Eio.Io (e, _) -> failwith (Printf.sprintf "%s: %s" path (Format.asprintf "%a" Eio.Exn.pp_err e)) in
  let result = f socket in
  Websocket.close socket;
  result

(* ── responses that go on ── *)

let stream ?(headers = []) ?host ?endpoint ?json ?form ?body ?meth ?(expect = [ status_2xx ]) path f =
  let s = session () in
  let url, path = target s ?endpoint path in
  let body, typed = encode_body ?json ?form ?body () in
  let meth = match meth with Some m -> m | None -> if body = "" then "GET" else "POST" in
  let headers = typed @ headers @ List.filter (fun (k, _) -> Http_client.find k headers = None) s.who.headers in
  Eio.Switch.run @@ fun sw ->
  let response, read =
    try Http_client.stream ~sw ~net:s.net url ~meth ~path ~body ~headers:(cookies s @ host_header (if host = None then s.who.host else host) @ headers)
    with Eio.Io (e, _) -> failwith (Printf.sprintf "%s %s: %s" meth path (Format.asprintf "%a" Eio.Exn.pp_err e))
  in
  List.iter (fun (a : assertion) -> a response) expect;
  f (Stream.make ~sw read)

(* ── waiting, receiving, load ── *)

let eventually = Limit.eventually

let sink f =
  let stub = Stub.http () in
  Fun.protect ~finally:(fun () -> Stub.close stub) (fun () ->
      f ~url:(Stub.url stub) ~received:(fun () -> Stub.received stub);
      Stub.received stub)

let load ?clients ?calls ?seconds f =
  let s = session () in
  let client work =
    Eio.Switch.run (fun sw -> Eio.Fiber.with_binding key { s with who = { s.who with jar = s.who.jar }; last = None; kept = None; keep = Some sw } work)
  in
  let result = Load.run ?clients ?calls ?seconds ~client f in
  Option.iter (fun section -> Reporter.note section (Load.to_string result)) s.section;
  result

let basic_auth user password = ("Authorization", "Basic " ^ Base64.encode_string (user ^ ":" ^ password))
let bearer token = ("Authorization", "Bearer " ^ token)

(* ── tests ── *)

let tier = "http"

let judged f =
  let started = Hunt_unit.Moment.passed () in
  let outcome = match f () with
    | () -> Hunt_unit.Report.Passed
    | exception (Eio.Cancel.Cancelled _ as e) -> raise e
    | exception Hunt_unit.Skipped why -> Skipped why
    | exception e -> Failed (Scenario.explain e)
  in
  (outcome, (Hunt_unit.Moment.passed () -. started) *. 1000.)

let check name body =
  let s = session () in
  s.checks <- s.checks + 1;
  let outcome, ms = judged (fun () -> Eio.Fiber.with_binding key { s with last = None; who = { s.who with jar = Jar.empty } } body) in
  match s.section, outcome with
  | Some section, _ -> Reporter.case section ~tier ~grep:s.file ~case:{ (Hunt_unit.by_hand name) with file = "" } ~ms outcome
  | None, Failed m -> failwith (name ^ ": " ^ m)
  | None, _ -> ()

let session_of (w : Scenario.world) app section file =
  { net = Eio.Stdenv.net w.env; app; section; file; last = None; who = anyone (); checks = 0; kept = None; keep = None }

let beside w app f = Eio.Fiber.with_binding key (session_of w app None "") f

let register ?app (case : Hunt_unit.case) body =
  Scenario.add ~tier ?app case (fun w app section ->
      let s = session_of w app (Some section) case.name in
      Reporter.heading section case.name ~note:(match app with Some a -> Url.origin (App.url a) | None -> "");
      let outcome, ms = judged (fun () -> Eio.Fiber.with_binding key s (fun () -> Scenario.limited case ~default:300. body)) in
      (* the checks reported themselves; a suite without any is one test *)
      if s.checks = 0 || outcome <> Passed then Reporter.case section ~tier ~case ~ms outcome)

let suite ?app name body = register ?app (Hunt_unit.by_hand name) body

module Ppx = struct
  let suite case body = register case body
end

(* ── inline tests ── *)

let%test "one body per request" = match encode_body ~json:`Null ~body:"x" () with _ -> false | exception Invalid_argument _ -> true

let%golden "a multipart body" =
  String.concat "" (String.split_on_char '\r' (multipart_body [ field "title" "hi"; file ~name:"cv" ~filename:"a \"b\".txt" ~content_type:"text/plain" "DATA" ]))
[@@is {|
  ------HuntBoundaryZ9xK3mQ7vP1nT0
  Content-Disposition: form-data; name="title"

  hi
  ------HuntBoundaryZ9xK3mQ7vP1nT0
  Content-Disposition: form-data; name="cv"; filename="a %22b%22.txt"
  Content-Type: text/plain

  DATA
  ------HuntBoundaryZ9xK3mQ7vP1nT0--
|}]

let%test "pairs are escaped" = encode_pairs [ ("q", "a b&c"); ("n", "1") ] = "q=a%20b%26c&n=1"

let%test_unit "where a redirect leads" =
  let here = Url.parse "http://localhost:4000" in
  let to_ location = let u, path = redirected here ~from:"/a/b?x=1" location in (u.port, path) in
  Hunt_unit.check_eq "each kind" ~expected:[ (4000, "/dash?x=1"); (4000, "/a/dash"); (8080, "/dash"); (80, "/") ]
    ~got:(List.map to_ [ "/dash?x=1"; "dash"; "http://localhost:8080/dash"; "http://localhost" ])

let%test "basic auth" = basic_auth "user" "pass" = ("Authorization", "Basic dXNlcjpwYXNz")

let%test "a request outside of a test says so" =
  match get "/" with () -> false | exception Failure m -> contains m "outside of a test"
