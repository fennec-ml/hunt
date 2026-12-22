type message = Text of string | Binary of string | Close of int * string | Ping of string | Pong of string

exception Broken of string

let broken fmt = Printf.ksprintf (fun s -> raise (Broken s)) fmt

(* The key is meant to be unpredictable, against caches between browsers and servers they do not know. A test has no use for
   that, and the same bytes every time are easier to look at. *)
let mask = "\x37\xfa\x21\x3d"

let masked_with key s =
  let b = Bytes.of_string s in
  for i = 0 to Bytes.length b - 1 do
    Bytes.unsafe_set b i (Char.unsafe_chr (Char.code (Bytes.unsafe_get b i) lxor Char.code key.[i land 3]))
  done;
  Bytes.unsafe_to_string b

let encode ~masked message =
  let opcode, payload =
    match message with
    | Text s -> (0x1, s)
    | Binary s -> (0x2, s)
    | Close (1005, _) -> (0x8, "")
    | Close (code, reason) -> (0x8, Printf.sprintf "%c%c%s" (Char.chr (code lsr 8 land 0xff)) (Char.chr (code land 0xff)) reason)
    | Ping s -> (0x9, s)
    | Pong s -> (0xA, s)
  in
  let n = String.length payload in
  let b = Buffer.create (n + 14) in
  let flag = if masked then 0x80 else 0 in
  Buffer.add_uint8 b (0x80 lor opcode);
  if n < 126 then Buffer.add_uint8 b (flag lor n)
  else if n < 65536 then (Buffer.add_uint8 b (flag lor 126); Buffer.add_uint16_be b n)
  else (Buffer.add_uint8 b (flag lor 127); Buffer.add_int64_be b (Int64.of_int n));
  if masked then (Buffer.add_string b mask; Buffer.add_string b (masked_with mask payload)) else Buffer.add_string b payload;
  Buffer.contents b

let max_size = 256 * 1024 * 1024

let frame ~take ~masked =
  let head = take 2 in
  let b0 = Char.code head.[0] and b1 = Char.code head.[1] in
  if b0 land 0x70 <> 0 then broken "a frame has reserved bits set (an extension nobody asked for?)";
  if b1 land 0x80 <> 0 <> masked then broken (if masked then "the client sent a frame unmasked" else "the server masked a frame");
  let length =
    match b1 land 0x7f with
    | 126 -> String.get_uint16_be (take 2) 0
    | 127 -> Int64.to_int (String.get_int64_be (take 8) 0)
    | n -> n
  in
  if length < 0 || length > max_size then broken "a frame claims %d bytes" length;
  let key = if masked then take 4 else "" in
  let payload = if length = 0 then "" else take length in
  (b0 land 0x80 <> 0, b0 land 0x0f, if masked then masked_with key payload else payload)

let close_of payload =
  match String.length payload with
  | 0 -> Close (1005, "")
  | 1 -> broken "a close frame with half a code"
  | n -> Close (String.get_uint16_be payload 0, String.sub payload 2 (n - 2))

let read ~take ~masked ~control =
  let rec rest kind b =
    match frame ~take ~masked with
    | last, 0x0, s -> Buffer.add_string b s; if last then kind (Buffer.contents b) else rest kind b
    | _, 0x8, s -> close_of s
    | _, 0x9, s -> control (Ping s); rest kind b
    | _, 0xA, s -> control (Pong s); rest kind b
    | _, op, _ -> broken "opcode %d between the fragments of a message" op
  in
  let message kind last s = if last then kind s else (let b = Buffer.create 256 in Buffer.add_string b s; rest kind b) in
  match frame ~take ~masked with
  | last, 0x1, s -> message (fun s -> Text s) last s
  | last, 0x2, s -> message (fun s -> Binary s) last s
  | true, 0x8, s -> close_of s
  | true, 0x9, s -> Ping s
  | true, 0xA, s -> Pong s
  | _, op, _ -> broken "an unexpected frame, opcode %d" op

let accept key = Base64.encode_string Digestif.SHA1.(to_raw_string (digest_string (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))

(* ── the client's connection ── *)

type writer = { sink : Eio.Flow.sink_ty Eio.Resource.t; turn : Eio.Mutex.t }

(* A long frame leaves in several pieces, and other fibers run in between: each waits its turn, and a frame that has begun
   is finished even if its test is over. *)
let write w m = Eio.Mutex.use_ro w.turn (fun () -> Eio.Cancel.protect (fun () -> Eio.Flow.copy_string (encode ~masked:true m) w.sink))

let open_ ~sw ~net ?(headers = []) ?(protocols = []) (url : Url.t) =
  let path = if url.path = "" then "/" else url.path in
  let key = Base64.encode_string "hunt-0123456789a" in
  let offered = if protocols = [] then [] else [ ("Sec-WebSocket-Protocol", String.concat ", " protocols) ] in
  let response, flow, reader =
    Http_client.upgrade ~sw ~net url ~path
      ~headers:([ ("Upgrade", "websocket"); ("Connection", "Upgrade"); ("Sec-WebSocket-Key", key); ("Sec-WebSocket-Version", "13") ] @ offered @ headers)
  in
  if response.status <> 101 then
    failwith (Printf.sprintf "%s is no WebSocket: the server answered %d%s" path response.status (if response.body = "" then "" else "\n" ^ Expect.preview response.body));
  if Http_client.find "sec-websocket-accept" response.headers <> Some (accept key) then
    failwith (path ^ ": the server's Sec-WebSocket-Accept does not answer the key it was sent");
  (response, { sink = (flow :> Eio.Flow.sink_ty Eio.Resource.t); turn = Eio.Mutex.create () }, reader)

let%test "the accept key of RFC 6455" = accept "dGhlIHNhbXBsZSBub25jZQ==" = "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
let%test "the masked frame of RFC 6455" = encode ~masked:true (Text "Hello") = "\x81\x85\x37\xfa\x21\x3d\x7f\x9f\x4d\x51\x58"

let%fixture reading ?(masked = false) bytes =
  let at = ref 0 and controls = ref [] in
  let take n = if !at + n > String.length bytes then raise End_of_file else (at := !at + n; String.sub bytes (!at - n) n) in
  let m = read ~take ~masked ~control:(fun c -> controls := c :: !controls) in
  (m, List.rev !controls)

let%test "fragments are joined, a ping between them passed on" =
  reading "\x01\x03Hel\x89\x01?\x80\x02lo" = (Text "Hello", [ Ping "?" ])

let%test "a masked frame from a server is refused" =
  match reading (encode ~masked:true (Text "x")) with _ -> false | exception Broken m -> Hunt_unit.contains m "masked"

let%test "a close has a code and a reason, or neither" =
  reading (encode ~masked:false (Close (4001, "bye"))) = (Close (4001, "bye"), []) && reading "\x88\x00" = (Close (1005, ""), [])

let%test "every length of the header" =
  List.for_all (fun n -> let m = Binary (String.make n 'x') in reading ~masked:true (encode ~masked:true m) = (m, [])) [ 0; 125; 126; 65535; 65536 ]

let%prop "reading undoes encoding" = fun (s : string) (masked : bool) -> reading ~masked (encode ~masked (Text s)) = (Text s, [])
