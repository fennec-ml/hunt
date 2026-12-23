(* Threads and blocking sockets, not fibers: a stub then works in every kind of test, an inline one without an
   event loop included, and answers while the test itself waits. *)

type request = { meth : string; path : string; query : (string * string) list; headers : (string * string) list; body : string }
type attachment = Mime.attachment = { filename : string; content_type : string; data : string }

type mail = {
  from : string;
  recipients : string list;
  subject : string;
  text : string;
  html : string;
  attachments : attachment list;
  headers : (string * string) list;
  body : string;
}

type reply = Reply of { status : int; headers : (string * string) list; body : string } | Pieces of { status : int; headers : (string * string) list; every : float; pieces : string list } | Hang_up | Pass | After of float * reply

let reply ?(status = 200) ?(headers = []) body = Reply { status; headers; body }
let json ?status j = reply ?status ~headers:[ ("Content-Type", "application/json") ] (Yojson.Safe.to_string j)
let stream ?(status = 200) ?(headers = []) ?(every = 0.) pieces = Pieces { status; headers; every; pieces }
let hang_up = Hang_up
let pass = Pass
let after seconds r = After (seconds, r)

let rec parts = function
  | Reply { status; headers; body } -> (0., `Answer (status, headers, body))
  | Pieces { status; headers; pieces; _ } -> (0., `Answer (status, headers, String.concat "" pieces))
  | Hang_up -> (0., `Hang_up)
  | Pass -> (0., `Pass)
  | After (s, r) -> let more, r = parts r in (s +. more, r)

type 'a t = { port : int; scheme : string; lock : Mutex.t; mutable got : 'a list; mutable closed : bool; mutable stop : unit -> unit }

let locked t f = Mutex.protect t.lock f
let received t = locked t (fun () -> List.rev t.got)
let clear t = locked t (fun () -> t.got <- [])
let record t x = locked t (fun () -> t.got <- x :: t.got)
let url t = Printf.sprintf "%s://127.0.0.1:%d" t.scheme t.port
let port t = t.port

let close t =
  if not t.closed then begin
    t.closed <- true;
    t.stop ()
  end

let await ?(within = 5.) t n =
  match Limit.until within (fun () -> let got = received t in if List.length got >= n then Some got else None) with
  | Ok got -> got
  | Error slow -> failwith (Printf.sprintf "%s received %d of %d within %.0f s%s" (url t) (List.length (received t)) n within slow)

let listen ?(port = 0) scheme serve =
  (* a client that hangs up early is not the end of the test run *)
  if Sys.unix then Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let socket = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt socket Unix.SO_REUSEADDR true;
  Ambient.unless_opam_forbids (fun () -> Unix.bind socket (Unix.ADDR_INET (Unix.inet_addr_loopback, port)));
  Unix.listen socket 64;
  let port = match Unix.getsockname socket with Unix.ADDR_INET (_, p) -> p | Unix.ADDR_UNIX _ -> assert false in
  let t = { port; scheme; lock = Mutex.create (); got = []; closed = false; stop = ignore } in
  let connection fd =
    let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
    (try serve t ic oc with End_of_file | Sys_error _ | Unix.Unix_error _ | Exit -> ());
    try Unix.close fd with Unix.Unix_error _ -> ()
  in
  let rec accept () =
    match Unix.accept ~cloexec:true socket with
    | fd, _ when t.closed -> Unix.close fd
    | fd, _ -> ignore (Thread.create connection fd); accept ()
    | exception Unix.Unix_error ((Unix.EINTR | Unix.ECONNABORTED), _, _) when not t.closed -> accept ()
    | exception Unix.Unix_error _ -> ()
  in
  (* The socket is closed by the thread that waits on it. Closed by another, its number may already be that of the next stub
     when this thread looks again, and it would take that one's callers. A caller of our own ends its wait; if the system has no
     port left for one, the thread waits for the next caller, and nobody for the thread. *)
  let waiting = Thread.create (fun () -> accept (); Unix.close socket) () in
  t.stop <-
    (fun () ->
      let caller = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
      let told = match Unix.connect caller (Unix.ADDR_INET (Unix.inet_addr_loopback, port)) with () -> true | exception Unix.Unix_error _ -> false in
      Unix.close caller;
      if told then Thread.join waiting);
  t

let line ic = let l = input_line ic in if String.ends_with ~suffix:"\r" l then String.sub l 0 (String.length l - 1) else l

(* ── HTTP ── *)

let decode s =
  let b = Buffer.create (String.length s) and n = String.length s in
  let rec go i =
    if i < n then
      match s.[i] with
      | '+' -> Buffer.add_char b ' '; go (i + 1)
      | '%' when i + 2 < n -> (
        match int_of_string_opt ("0x" ^ String.sub s (i + 1) 2) with
        | Some c -> Buffer.add_char b (Char.chr c); go (i + 3)
        | None -> Buffer.add_char b '%'; go (i + 1))
      | c -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  Buffer.contents b

let decode_pairs s =
  if s = "" then []
  else
    List.map
      (fun kv -> match String.index_opt kv '=' with
         | Some i -> (decode (String.sub kv 0 i), decode (String.sub kv (i + 1) (String.length kv - i - 1)))
         | None -> (decode kv, ""))
      (String.split_on_char '&' s)

let request ~meth ~target ~headers ~body =
  let path, query =
    match String.index_opt target '?' with
    | Some i -> (String.sub target 0 i, decode_pairs (String.sub target (i + 1) (String.length target - i - 1)))
    | None -> (target, [])
  in
  { meth; path = (if path = "" then "/" else path); query; headers; body }

let rec read_headers ic = match line ic with "" -> [] | l -> ( match Mime.header l with Some h -> h :: read_headers ic | None -> read_headers ic)

let rec read_chunks ic b =
  let l = line ic in
  let size = match String.index_opt l ';' with Some i -> String.sub l 0 i | None -> l in
  match int_of_string_opt ("0x" ^ String.trim size) with
  | Some 0 -> ignore (read_headers ic)
  | Some n when n > 0 -> Buffer.add_string b (really_input_string ic n); ignore (line ic); read_chunks ic b
  | _ -> raise Exit

let read_request ic =
  match String.split_on_char ' ' (line ic) with
  | meth :: target :: _ ->
    let headers = read_headers ic in
    let body =
      if Http_client.mentions "transfer-encoding" "chunked" headers then (let b = Buffer.create 1024 in read_chunks ic b; Buffer.contents b)
      else match Option.bind (Http_client.find "content-length" headers) int_of_string_opt with Some n -> really_input_string ic n | None -> ""
    in
    request ~meth ~target ~headers ~body
  | _ -> raise Exit

(* the answer to a HEAD has no body, and a client on a kept connection would take one for the next answer *)
let rec answer ~head oc = function
  | After (s, r) -> Thread.delay s; answer ~head oc r
  | Hang_up -> raise Exit
  | Pass -> answer ~head oc (reply ~status:501 "this stub has nowhere to pass a request on to: Stub.pass is for intercept")
  | Pieces { status; headers; every; pieces } ->
    Printf.fprintf oc "HTTP/1.1 %d Stub\r\nTransfer-Encoding: chunked\r\n" status;
    List.iter (fun (k, v) -> Printf.fprintf oc "%s: %s\r\n" k v) headers;
    output_string oc "\r\n";
    if not head then List.iteri (fun i p -> if i > 0 && every > 0. then Thread.delay every; if p <> "" then Printf.fprintf oc "%x\r\n%s\r\n%!" (String.length p) p) pieces;
    if not head then output_string oc "0\r\n\r\n";
    flush oc
  | Reply { status; headers; body } ->
    Printf.fprintf oc "HTTP/1.1 %d Stub\r\nContent-Length: %d\r\n" status (String.length body);
    List.iter (fun (k, v) -> Printf.fprintf oc "%s: %s\r\n" k v) headers;
    output_string oc "\r\n";
    if not head then output_string oc body;
    flush oc

let http ?port ?(handler = fun _ -> reply "ok") () : request t =
  listen ?port "http" (fun t ic oc ->
      let rec serve () =
        let r = read_request ic in
        record t r;
        answer ~head:(r.meth = "HEAD") oc (try handler r with e -> reply ~status:500 ("the stub's handler raised: " ^ Hunt_unit.describe e));
        if not (Http_client.mentions "connection" "close" r.headers) then serve ()
      in
      serve ())

(* ── WebSockets ── *)

let websocket ?port ?(greeting = []) ?(handler = fun _ -> []) () : string t =
  listen ?port "ws" (fun t ic oc ->
      let send m = output_string oc (Ws_wire.encode ~masked:false m); flush oc in
      let say = List.iter (fun s -> send (Text s)) in
      let request = read_request ic in
      match Http_client.find "sec-websocket-key" request.headers with
      | None -> answer ~head:false oc (reply ~status:426 ~headers:[ ("Upgrade", "websocket") ] "a WebSocket stub")
      | Some key ->
        Printf.fprintf oc "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: %s\r\n\r\n%!" (Ws_wire.accept key);
        say greeting;
        let control = function Ws_wire.Ping s -> send (Pong s) | _ -> () in
        let rec serve () =
          match Ws_wire.read ~take:(really_input_string ic) ~masked:true ~control with
          | Text s | Binary s -> record t s; say (handler s); serve ()
          | (Ping _ | Pong _) as c -> control c; serve ()
          | Close (code, _) -> send (Close (code, ""))
          | exception Ws_wire.Broken m -> send (Close (1002, m))
        in
        serve ())

(* ── SMTP ── *)

let parse_mail ~from ~recipients lines : mail =
  let rec split head = function "" :: rest -> (List.rev head, rest) | l :: rest -> split (l :: head) rest | [] -> (List.rev head, []) in
  let head, body = split [] lines in
  let headers = List.filter_map Mime.header (Mime.unfold head) and body = String.concat "\n" body in
  let { Mime.text; html; attachments } = Mime.read ~headers body in
  let headers = List.map (fun (k, v) -> (k, Mime.words v)) headers in
  { from; recipients; subject = Option.value (Http_client.find "subject" headers) ~default:""; text; html; attachments; headers; body }

let address l = match String.index_opt l '<', String.index_opt l '>' with Some i, Some j when j > i -> String.sub l (i + 1) (j - i - 1) | _ -> ""

let smtp () : mail t =
  listen "smtp" (fun t ic oc ->
      let say s = output_string oc (s ^ "\r\n"); flush oc in
      let rec data acc = match line ic with "." -> List.rev acc | l -> data ((if String.starts_with ~prefix:".." l then String.sub l 1 (String.length l - 1) else l) :: acc) in
      let rec serve from recipients =
        let l = line ic in
        match String.uppercase_ascii (if String.length l >= 4 then String.sub l 0 4 else l) with
        | "EHLO" -> say "250-stub"; say "250-AUTH PLAIN LOGIN"; say "250 8BITMIME"; serve from recipients
        | "MAIL" -> say "250 ok"; serve (address l) []
        | "RCPT" -> say "250 ok"; serve from (address l :: recipients)
        | "DATA" ->
          say "354 go on";
          record t (parse_mail ~from ~recipients:(List.rev recipients) (data []));
          say "250 ok";
          serve "" []
        | "AUTH" ->
          (match String.split_on_char ' ' (String.uppercase_ascii l) with
           | [ _; "LOGIN" ] -> say "334 VXNlcm5hbWU6"; ignore (line ic); say "334 UGFzc3dvcmQ6"; ignore (line ic)
           | [ _; "PLAIN" ] -> say "334 "; ignore (line ic)
           | _ -> ());
          say "235 ok";
          serve from recipients
        | "QUIT" -> say "221 bye"
        | _ -> say "250 ok"; serve from recipients
      in
      say "220 stub ready";
      serve "" [])

let%test "query strings" = decode_pairs "a=1+2&b=%26%3d&c" = [ ("a", "1 2"); ("b", "&="); ("c", "") ]

let%test "a mail, its folded header joined" =
  let m = parse_mail ~from:"a@x" ~recipients:[ "b@x" ] [ "To: b@x"; "Subject: Your"; "  receipt"; ""; "Hello"; ""; "Bye" ] in
  m.subject = "Your receipt" && m.body = "Hello\n\nBye" && m.text = m.body
