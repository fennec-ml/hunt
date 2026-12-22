module Text = Hunt_unit.Text

type response = Http_client.response = { status : int; headers : (string * string) list; body : string }
type assertion = response -> unit

let fail fmt = Printf.ksprintf failwith fmt
let preview s = if String.length s <= 200 then s else String.sub s 0 197 ^ "..."
let expect (f : response -> unit) : assertion = f

(* ── status ── *)

let status code r = if r.status <> code then fail "status %d, expected %d\nbody: %s" r.status code (preview r.body)
let status_not code r = if r.status = code then fail "status %d, expected any other" code
let family n r = if r.status / 100 <> n then fail "status %d, expected %dxx\nbody: %s" r.status n (preview r.body)
let status_2xx = family 2
let status_3xx = family 3
let status_4xx = family 4
let status_5xx = family 5

(* ── body ── *)

let regex pattern = Re.compile (Re.Pcre.re pattern)
let body_contains needle r = if not (Text.contains r.body needle) then fail "the body does not contain %S\nbody: %s" needle (preview r.body)
let body_not_contains needle r = if Text.contains r.body needle then fail "the body contains %S\nbody: %s" needle (preview r.body)
let body_is expected r = if r.body <> expected then fail "the body differs\n%s" (Hunt_unit.Diff.strings ~expected ~got:r.body)
let body_matches pattern =
  let re = regex pattern in
  fun r -> if not (Re.execp re r.body) then fail "the body does not match /%s/\nbody: %s" pattern (preview r.body)
let body_length n r = if String.length r.body <> n then fail "the body has %d bytes, expected %d" (String.length r.body) n
let min_body_length n r = if String.length r.body < n then fail "the body has %d bytes, expected at least %d" (String.length r.body) n
let body_empty r = if r.body <> "" then fail "the body is not empty (%d bytes): %s" (String.length r.body) (preview r.body)
let body_not_empty r = if r.body = "" then fail "the body is empty"

(* ── headers ── *)

let the_header name r = match Http_client.find name r.headers with Some v -> v | None -> fail "no %s header" name
let header_is name expected r = let v = the_header name r in if v <> expected then fail "%s: %S, expected %S" name v expected
let header_contains name needle r = let v = the_header name r in if not (Text.contains v needle) then fail "%s: %S does not contain %S" name v needle
let has_header name r = ignore (the_header name r)
let no_header name r = Option.iter (fun v -> fail "a %s header is there: %S" name v) (Http_client.find name r.headers)
let content_type = header_contains "Content-Type"
let is_json = content_type "json"
let is_html = content_type "html"
let redirect_to target r = status_3xx r; header_contains "Location" target r

(* ── HTML, by selector ── *)

let matches found selector = match List.length found with 1 -> Printf.sprintf "1 element matches %S" selector | n -> Printf.sprintf "%d elements match %S" n selector

(* what there is instead: as much of the selector as finds something *)
let nearest page selector =
  let rec shorter s =
    match String.rindex_opt (String.trim s) ' ' with
    | None -> None
    | Some i -> ( let s = String.trim (String.sub s 0 i) in match Selector.all page s with [] | (exception Failure _) -> shorter s | found -> Some (s, found))
  in
  match shorter selector with
  | Some (s, found) -> Printf.sprintf "%s is there: %s" s (Html.show (List.hd found))
  | None -> "the page says: " ^ preview (Html.text page)

let elements selector r = let page = Html.parse r.body in (page, Selector.all page selector)
let element selector r = match elements selector r with _, e :: _ -> e | page, [] -> fail "nothing matches %S\n%s" selector (nearest page selector)
let html_has selector r = ignore (element selector r)
let html_has_no selector r = match elements selector r with _, [] -> () | _, (e :: _ as l) -> fail "%s: %s" (matches l selector) (Html.show e)

let html_text selector text r =
  let _, found = elements selector r in
  if found = [] then html_has selector r;
  if not (List.exists (fun e -> Text.contains (Html.text e) (Html.squash text)) found) then
    fail "%S says %s\nand nowhere %S" selector (String.concat ", " (List.map (fun e -> Printf.sprintf "%S" (preview (Html.text e))) (List.filteri (fun i _ -> i < 8) found))) text

let html_count selector n r =
  let page, found = elements selector r in
  let l = List.length found in
  if l <> n then fail "%s, expected %d\n%s" (matches found selector) n (if l = 0 then nearest page selector else String.concat "\n" (List.map Html.show (List.filteri (fun i _ -> i < 8) found)))

let html_attr selector name expected r =
  let e = element selector r in
  match List.assoc_opt name e.attrs with
  | Some v when v = expected -> ()
  | Some v -> fail "%S has %s=%S, expected %S" selector name v expected
  | None -> fail "%S has no %s: %s" selector name (Html.show e)

(* ── cookies ── *)

let set_cookies headers =
  List.filter_map
    (fun (k, v) ->
      if String.lowercase_ascii k <> "set-cookie" then None
      else
        let pair = match String.index_opt v ';' with Some i -> String.sub v 0 i | None -> v in
        Option.map (fun i -> (String.trim (String.sub pair 0 i), String.trim (String.sub pair (i + 1) (String.length pair - i - 1)))) (String.index_opt pair '='))
    headers

let months = [ "jan"; "feb"; "mar"; "apr"; "may"; "jun"; "jul"; "aug"; "sep"; "oct"; "nov"; "dec" ]

(* "Thu, 01 Jan 1970 00:00:00 GMT", with spaces or dashes, before now *)
let past date =
  match Scanf.sscanf (String.map (function '-' -> ' ' | c -> c) date) "%_s@, %d %s %d %d:%d:%d" (fun d m y h mi s -> (y, m, d, h, mi, s)) with
  | exception (Scanf.Scan_failure _ | Failure _ | End_of_file) -> false
  | y, m, d, h, mi, s ->
    let t = Unix.gmtime (Unix.time ()) in
    let month = Option.value (List.find_index (String.equal (String.lowercase_ascii m)) months) ~default:0 in
    ((if y < 100 then 2000 + y else y), month, d, h, mi, s) <= (t.tm_year + 1900, t.tm_mon, t.tm_mday, t.tm_hour, t.tm_min, t.tm_sec)

(* the cookies a response takes back *)
let removed_cookies headers =
  List.filter
    (fun (k, v) ->
      String.lowercase_ascii k = "set-cookie"
      && List.exists
           (fun a ->
             match List.map String.trim (String.split_on_char '=' a) with
             | [ k; n ] when String.lowercase_ascii k = "max-age" -> Option.fold ~none:false ~some:(fun n -> n <= 0) (int_of_string_opt n)
             | [ k; date ] when String.lowercase_ascii k = "expires" -> past date
             | _ -> false)
           (List.tl (String.split_on_char ';' v)))
    headers
  |> set_cookies |> List.map fst

let has_cookie name r = if not (List.mem_assoc name (set_cookies r.headers)) then fail "no cookie %S is set" name
let no_cookie name r = if List.mem_assoc name (set_cookies r.headers) then fail "the cookie %S is set" name

(* ── JSON, by dotted path ── *)

type json = Yojson.Safe.t

let parse_json r : json = try Yojson.Safe.from_string r.body with Yojson.Json_error m -> fail "the body is not JSON: %s\nbody: %s" m (preview r.body)
let show : json -> string = Yojson.Safe.to_string
let plain : json -> string = function `String s -> s | v -> show v

let rec walk (j : json) = function
  | [] -> Some j
  | key :: rest -> (
    match j with
    | `Assoc fields -> Option.bind (List.assoc_opt key fields) (fun v -> walk v rest)
    | `List items -> Option.bind (Option.bind (int_of_string_opt key) (List.nth_opt items)) (fun v -> walk v rest)
    | _ -> None)

let find_json path r = walk (parse_json r) (if path = "" then [] else String.split_on_char '.' path)
let at path r = match find_json path r with Some v -> v | None -> fail "no %s in the JSON\nbody: %s" path (preview r.body)

(* the value at [path], as [what] by [read] *)
let typed what read path r = match read (at path r) with Some v -> v | None -> fail "%s is not %s: %s" path what (show (at path r))
let text = typed "a string" (function `String s -> Some s | _ -> None)
let items = typed "an array" (function `List l -> Some l | _ -> None)
let has path what read r = ignore (typed what (fun j -> if read j then Some () else None) path r)

let json_has path r = ignore (at path r)
let json_path_is path expected r = let v = at path r in if plain v <> expected then fail "%s is %s, expected %s" path (show v) expected
let json_is path (expected : json) r =
  let v = at path r in
  if not (Yojson.Safe.equal (Yojson.Safe.sort v) (Yojson.Safe.sort expected)) then
    fail "%s differs\n%s" (if path = "" then "the JSON" else path)
      (Hunt_unit.Diff.strings ~expected:(Yojson.Safe.pretty_to_string expected) ~got:(Yojson.Safe.pretty_to_string v))
let json_path_contains path needle r = let s = text path r in if not (Text.contains s needle) then fail "%s is %S, without %S" path s needle
let json_path_matches path pattern =
  let re = regex pattern in
  fun r -> let s = text path r in if not (Re.execp re s) then fail "%s is %S, which does not match /%s/" path s pattern
let json_length path n r = let l = List.length (items path r) in if l <> n then fail "%s has %d elements, expected %d" path l n
let json_is_string path r = ignore (text path r)
let json_is_array path r = ignore (items path r)
let json_is_number path = has path "a number" (function `Int _ | `Intlit _ | `Float _ -> true | _ -> false)
let json_is_bool path = has path "a boolean" (function `Bool _ -> true | _ -> false)
let json_is_null path = has path "null" (function `Null -> true | _ -> false)
let uuid = regex "^[0-9a-fA-F]{8}(-[0-9a-fA-F]{4}){3}-[0-9a-fA-F]{12}$"
let datetime = regex "^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}"
let like what re path r = let s = text path r in if not (Re.execp re s) then fail "%s is not %s: %S" path what s
let json_is_uuid = like "a UUID" uuid
let json_is_datetime = like "a date and time" datetime

(* ── tests ── *)

let%fixture answer ?(status = 200) ?(headers = []) body : response = { status; headers; body }

let%fixture fails (a : assertion) r = match a r with () -> false | exception Failure _ -> true

let%test_unit "status" =
  let r status = answer ~status "" in
  status 200 (r 200); status_2xx (r 201); status_3xx (r 302); status_4xx (r 404); status_5xx (r 503); status_not 500 (r 200);
  Hunt_unit.check "wrong ones" (fails (status 200) (r 404) && fails status_2xx (r 302) && fails (status_not 500) (r 500))

let%test_unit "body" =
  let r = answer "hello 42" in
  body_contains "ell" r; body_not_contains "z" r; body_is "hello 42" r; body_length 8 r; min_body_length 3 r; body_matches "\\d+$" r;
  body_not_empty r; body_empty (answer "");
  Hunt_unit.check "wrong ones" (List.for_all (fun a -> fails a r) [ body_contains "z"; body_is "x"; body_length 1; body_empty; body_matches "^\\d" ])

let%test_unit "headers and cookies" =
  let r = answer ~status:302 ~headers:[ ("content-type", "application/json"); ("LOCATION", "/home?a=1"); ("Set-Cookie", "sid=a=b; Path=/; HttpOnly") ] "" in
  is_json r; header_is "Content-Type" "application/json" r; redirect_to "/home" r; no_header "X" r; has_cookie "sid" r; no_cookie "x" r;
  Hunt_unit.check_eq "cookies" ~expected:[ ("sid", "a=b") ] ~got:(set_cookies r.headers);
  Hunt_unit.check "wrong ones" (List.for_all (fun a -> fails a r) [ is_html; has_header "X"; no_header "location"; redirect_to "/away"; no_cookie "sid" ])

let%test "cookies taken back" =
  removed_cookies
    [ ("Set-Cookie", "a=1; Max-Age=0"); ("set-cookie", "b=; Path=/; Expires=Thu, 01 Jan 1970 00:00:00 GMT"); ("Set-Cookie", "c=1; Max-Age=60");
      ("Set-Cookie", "d=1; expires=Fri, 01-Jan-2100 00:00:00 GMT"); ("Set-Cookie", "e=1") ]
  = [ "a"; "b" ]

let%test_unit "HTML" =
  let r = answer {|<ul class=beds><li data-id=7>Dune  <b>bed</b><li>Oat</ul><p>Nothing else</p>|} in
  html_has ".beds li" r; html_has_no "ol" r; html_text "li" "Oat" r; html_text "li" "Dune bed" r; html_count "li" 2 r; html_attr "li" "data-id" "7" r;
  let said a = match a r with () -> "passed" | exception Failure m -> m in
  Hunt_unit.check_eq "in words"
    ~expected:[ "nothing matches \".beds .bed\"\n.beds is there: <ul class=\"beds\">Dune bed Oat"; "1 element matches \"p\": <p>Nothing else";
                "\"li\" says \"Dune bed\", \"Oat\"\nand nowhere \"Rye\""; "\"li\" has data-id=\"7\", expected \"8\"" ]
    ~got:[ said (html_has ".beds .bed"); said (html_has_no "p"); said (html_text "li" "Rye"); said (html_attr "li" "data-id" "8") ]

let%test_unit "JSON" =
  let r = answer {|{"user":{"name":"alice","tags":["a","b"]},"id":"550e8400-e29b-41d4-a716-446655440000","n":30,"ok":true,"none":null,"when":"2026-01-02T03:04:05Z"}|} in
  json_path_is "user.name" "alice" r; json_path_is "n" "30" r; json_path_is "user.tags.1" "b" r; json_length "user.tags" 2 r;
  json_is "user" (`Assoc [ ("tags", `List [ `String "a"; `String "b" ]); ("name", `String "alice") ]) r;
  json_is_uuid "id" r; json_is_datetime "when" r; json_is_number "n" r; json_is_bool "ok" r; json_is_null "none" r; json_is_array "user.tags" r;
  json_path_contains "user.name" "lic" r; json_path_matches "id" "^[0-9a-f-]+$" r;
  Hunt_unit.check "wrong ones"
    (List.for_all (fun a -> fails a r) [ json_has "user.age"; json_path_is "n" "31"; json_is_string "n"; json_is_uuid "when"; json_is "n" (`Int 1) ]
     && fails (json_has "a") (answer "nope"))
