(* HTTP/1.1 on Eio sockets, as much of it as a test needs: send a request, read the whole response. *)

type response = { status : int; headers : (string * string) list; body : string }

let find name headers =
  let name = String.lowercase_ascii name in
  List.find_map (fun (k, v) -> if String.equal (String.lowercase_ascii k) name then Some v else None) headers

let mentions name value headers =
  match find name headers with Some v -> Hunt_unit.Text.contains (String.lowercase_ascii v) value | None -> false

(* ── reading ── *)

let max_size = 256 * 1024 * 1024

let read_headers r =
  let rec go acc =
    match Eio.Buf_read.line r with
    | "" -> List.rev acc
    | line -> (
      match String.index_opt line ':' with
      | Some i ->
        go ((String.trim (String.sub line 0 i), String.trim (String.sub line (i + 1) (String.length line - i - 1))) :: acc)
      | None -> go acc)
  in
  go []

(* what arrived is what the test sees: a stream cut short, or malformed, ends the body there *)
let read_chunked r =
  let b = Buffer.create 1024 in
  let rec go () =
    let line = Eio.Buf_read.line r in
    let size = match String.index_opt line ';' with Some i -> String.sub line 0 i | None -> line in
    match int_of_string_opt ("0x" ^ String.trim size) with
    | Some 0 -> ignore (read_headers r) (* trailers, and the closing blank line *)
    | Some n when n > 0 ->
      Buffer.add_string b (Eio.Buf_read.take n r);
      ignore (Eio.Buf_read.line r);
      go ()
    | _ -> ()
  in
  (try go () with End_of_file | Eio.Buf_read.Buffer_limit_exceeded -> ());
  Buffer.contents b

let read_body r ~meth ~status headers =
  if meth = "HEAD" || status = 204 || status = 304 || status < 200 then ""
  else if mentions "transfer-encoding" "chunked" headers then read_chunked r
  else
    match Option.bind (find "content-length" headers) int_of_string_opt with
    | Some n when n >= 0 -> ( try Eio.Buf_read.take n r with End_of_file -> Eio.Buf_read.take_all r)
    | _ -> Eio.Buf_read.take_all r

let some r = let n = Eio.Buf_read.buffered_bytes r in if n = 0 then Eio.Buf_read.ensure r 1; Eio.Buf_read.take (max 1 (Eio.Buf_read.buffered_bytes r)) r

(* the same body as it comes *)
let read_pieces r ~meth ~status headers =
  if meth = "HEAD" || status = 204 || status = 304 then fun () -> raise End_of_file
  else if mentions "transfer-encoding" "chunked" headers then
    fun () ->
      match int_of_string_opt ("0x" ^ String.trim (List.hd (String.split_on_char ';' (Eio.Buf_read.line r)))) with
      | Some n when n > 0 -> let s = Eio.Buf_read.take n r in ignore (Eio.Buf_read.line r); s
      | _ -> raise End_of_file
  else begin
    let left = ref (Option.value (Option.bind (find "content-length" headers) int_of_string_opt) ~default:max_int) in
    fun () -> if !left <= 0 then raise End_of_file else let s = some r in left := !left - String.length s; s
  end

let rec read_response ?(read_body = read_body) r ~meth =
  let line = Eio.Buf_read.line r in
  let status =
    match String.split_on_char ' ' line with
    | _ :: code :: _ when String.starts_with ~prefix:"HTTP/" line -> int_of_string_opt code
    | _ -> None
  in
  match status with
  | None -> failwith (Printf.sprintf "not an HTTP response: %S" line)
  | Some status ->
    let headers = read_headers r in
    if status >= 100 && status < 200 && status <> 101 then read_response ~read_body r ~meth
    else { status; headers; body = read_body r ~meth ~status headers }

(* ── connecting ── *)

let rng = lazy (Mirage_crypto_rng_unix.use_default ())

(* a test checks the behaviour of its own server, a self-signed one as often as not: any certificate will do *)
let tls_config =
  lazy
    (match Tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) () with
     | Ok c -> c
     | Error (`Msg m) -> failwith ("TLS: " ^ m))

type connection = { flow : [ `R | `W | `Shutdown | `Flow ] Eio.Resource.t; reader : Eio.Buf_read.t; host : string; port : int }

let connection ~host ~port flow = { flow; reader = Eio.Buf_read.of_flow flow ~max_size; host; port }

let duplex flow = (flow :> [ `R | `W | `Shutdown | `Flow ] Eio.Resource.t)

(* IPv4 first. This machine needs nobody who knows its name, and in a jail or a container there may be nobody. *)
let addresses net (u : Url.t) =
  if Url.is_here u.host then List.map (fun ip -> `Tcp (ip, u.port)) Eio.Net.Ipaddr.[ V4.loopback; V6.loopback ]
  else
    let v4, others =
      List.partition
        (function `Tcp (ip, _) -> Eio.Net.Ipaddr.fold ip ~v4:(fun _ -> true) ~v6:(fun _ -> false) | `Unix _ -> false)
        (Eio.Net.getaddrinfo_stream ~service:(string_of_int u.port) net u.host)
    in
    v4 @ others

let connect ~sw ~net (u : Url.t) =
  let rec first = function
    | [ a ] -> Eio.Net.connect ~sw net a
    | a :: rest -> ( try Eio.Net.connect ~sw net a with Eio.Io _ -> first rest)
    | [] -> failwith ("no address for " ^ u.host)
  in
  let socket = first (addresses net u) in
  (* a request goes out whole, now *)
  Option.iter (fun fd -> Eio_unix.Fd.use_exn "nodelay" fd (fun fd -> try Unix.setsockopt fd Unix.TCP_NODELAY true with Unix.Unix_error _ -> ())) (Eio_unix.Resource.fd_opt socket);
  if Url.tls u then begin
    Lazy.force rng;
    let peer = Result.to_option (Result.bind (Domain_name.of_string u.host) Domain_name.host) in
    connection ~host:u.host ~port:u.port (duplex (Tls_eio.client_of_flow (Lazy.force tls_config) ?host:peer socket))
  end
  else connection ~host:u.host ~port:u.port (duplex socket)

let with_connection ~net u f = Eio.Switch.run (fun sw -> f (connect ~sw ~net u))

(* ── sending ── *)

let encode ~keep_alive ~host ~port ~meth ~path ~headers ~body =
  let b = Buffer.create (256 + String.length body) in
  let add = Buffer.add_string b in
  let header k v = add k; add ": "; add v; add "\r\n" in
  add meth; add " "; add (if path = "" then "/" else path); add " HTTP/1.1\r\n";
  if find "host" headers = None then header "Host" (Printf.sprintf "%s:%d" host port);
  if not keep_alive then header "Connection" "close";
  List.iter (fun (k, v) -> header k v) headers;
  if body <> "" || meth = "POST" || meth = "PUT" || meth = "PATCH" then header "Content-Length" (string_of_int (String.length body));
  add "\r\n";
  add body;
  Buffer.contents b

let send ?(keep_alive = false) c ~meth ~path ~headers ~body =
  Eio.Flow.copy_string (encode ~keep_alive ~host:c.host ~port:c.port ~meth ~path ~headers ~body) c.flow;
  read_response c.reader ~meth

let stream ~sw ~net u ~meth ~path ~headers ~body =
  let c = connect ~sw ~net u in
  Eio.Flow.copy_string (encode ~keep_alive:false ~host:c.host ~port:c.port ~meth ~path ~headers ~body) c.flow;
  let r = read_response c.reader ~meth ~read_body:(fun _ ~meth:_ ~status:_ _ -> "") in
  (r, read_pieces c.reader ~meth ~status:r.status r.headers)

let upgrade ~sw ~net u ~path ~headers =
  let c = connect ~sw ~net u in
  let r = send ~keep_alive:true c ~meth:"GET" ~path ~headers ~body:"" in
  (r, c.flow, c.reader)

type kept = connection

let keep = connect

let send_kept c ~meth ~path ~headers ~body =
  let r = send ~keep_alive:true c ~meth ~path ~headers ~body in
  let framed = meth = "HEAD" || r.body = "" || find "content-length" r.headers <> None || mentions "transfer-encoding" "chunked" r.headers in
  (r, framed && not (mentions "connection" "close" r.headers))

let reachable ~net u =
  match with_connection ~net u ignore with
  | () -> true
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception _ -> false

let request ~net (u : Url.t) ~meth ~path ?(headers = []) ?(body = "") () =
  with_connection ~net u (fun c -> send c ~meth ~path ~headers ~body)

let%test_unit "responses, as they come off the wire" =
  let read ?(meth = "GET") s = read_response (Eio.Buf_read.of_string s) ~meth in
  let body ?meth s = (read ?meth s).body in
  let is what expected got = Hunt_unit.check_eq what ~expected ~got in
  is "content-length" "hello" (body "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\nhelloEXTRA");
  is "until the end" "all of it" (body "HTTP/1.1 200 OK\r\n\r\nall of it");
  is "chunks" "abcd" (body "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\n2;x=y\r\ncd\r\n0\r\n\r\n");
  is "hexadecimal sizes" "0123456789abcdef" (body "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n10\r\n0123456789abcdef\r\n0\r\n\r\n");
  is "a broken stream keeps what came" "ab" (body "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nab\r\nGARBAGE");
  is "HEAD has no body, whatever its length says" "" (body ~meth:"HEAD" "HTTP/1.1 200 OK\r\nContent-Length: 5\r\n\r\n");
  is "an interim response is passed over" "ok" (body "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok")

let%prop "a chunked body never raises" = fun (s : string) ->
  ignore (read_chunked (Eio.Buf_read.of_string s)); true
