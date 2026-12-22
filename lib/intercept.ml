type t = (string * (Stub.request -> Stub.reply)) list

let none = []
let add address answer t = (address, answer) :: t

(* the browser takes ? for any character *)
let quoted address = String.concat "\\?" (String.split_on_char '?' address)

let patterns t =
  let pattern s = `Assoc [ ("urlPattern", `String s) ] in
  [ ("patterns", `List (List.concat_map (fun (a, _) -> let a = quoted a in [ pattern a; pattern (a ^ "\\?*") ]) t)) ]

let matches address url =
  let rec go i j =
    if i = String.length address then j = String.length url
    else if address.[i] = '*' then go (i + 1) j || (j < String.length url && go i (j + 1))
    else j < String.length url && address.[i] = url.[j] && go (i + 1) (j + 1)
  in
  go 0 0

(* an address without a query is meant with any *)
let covers address url = matches address url || match String.index_opt url '?' with Some i -> matches address (String.sub url 0 i) | None -> false

let%test "matching" =
  covers "https://a.com/*" "https://a.com/v1/x?y=1" && covers "https://a.com/x" "https://a.com/x?y=1" && covers "*.png" "http://b/c.png"
  && (not (covers "https://a.com/x" "https://a.com/xy")) && not (covers "https://a.com/x?y=2" "https://a.com/x?y=1")

let str s = `String s
let headers l = `List (List.map (fun (name, value) -> `Assoc [ ("name", str name); ("value", str value) ]) l)

(* A page may read an answer from elsewhere only if that place allows it, and this one is a test's: it does. *)
let allowed asked given =
  let has name l = Http_client.find name l <> None in
  match Http_client.find "origin" asked with
  | Some origin when not (has "access-control-allow-origin" given) ->
    let wish of_ name = Option.map (fun v -> (name, v)) (Http_client.find of_ asked) in
    [ ("Access-Control-Allow-Origin", origin); ("Access-Control-Allow-Credentials", "true") ]
    @ List.filter_map Fun.id
        [ wish "access-control-request-method" "Access-Control-Allow-Methods"; wish "access-control-request-headers" "Access-Control-Allow-Headers" ]
  | _ -> []

let decide t ~sleep event =
  let id = ("requestId", Cdp.field "requestId" event) and r = Cdp.field "request" event in
  let url = Cdp.string (Cdp.field "url" r) and meth = Cdp.string (Cdp.field "method" r) in
  let asked = match Cdp.field "headers" r with `Assoc l -> List.map (fun (k, v) -> (k, Cdp.string v)) l | _ -> [] in
  match List.find_opt (fun (address, _) -> covers address url) t with
  | None -> ("Fetch.continueRequest", [ id ])
  | Some (_, answer) -> (
    let fulfil status given body =
      ( "Fetch.fulfillRequest",
        [ id; ("responseCode", `Int status); ("responseHeaders", headers (given @ allowed asked given)); ("body", str (Base64.encode_string body)) ] )
    in
    if meth = "OPTIONS" && Http_client.find "access-control-request-method" asked <> None then fulfil 204 [] ""
    else
      let target = (Url.parse url).path in
      let wait, reply = Stub.parts (answer (Stub.request ~meth ~target ~headers:asked ~body:(Cdp.string (Cdp.field "postData" r)))) in
      if wait > 0. then sleep wait;
      match reply with
      | `Answer (status, given, body) -> fulfil status given body
      | `Pass -> ("Fetch.continueRequest", [ id ])
      | `Hang_up -> ("Fetch.failRequest", [ id; ("errorReason", str "ConnectionClosed") ]))
