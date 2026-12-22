(* A Chrome DevTools Protocol client on Eio: WebSocket (RFC 6455, the client's side) to the browser's debug port, and JSON
   commands over it. One fiber reads the socket and hands out everything that arrives, replies by their id and events to
   their handlers, so any number of fibers can have a command under way. Every command has a limit: a browser that died is
   an error, not a wait. *)

module J = Yojson.Safe

exception Protocol_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Protocol_error s)) fmt

(* ----------------------------------------------------------------- WebSocket frames *)
type ws = { sink : Eio.Flow.sink_ty Eio.Resource.t; r : Eio.Buf_read.t }

(* open a TCP connection, perform the HTTP Upgrade handshake, return a frame channel *)
let ws_connect ~sw net ~port ~path : ws =
  let flow = Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  let key = Base64.encode_string "hunt-cdp-0123456" in (* 16 bytes; value is not verified *)
  let req =
    Printf.sprintf
      "GET %s HTTP/1.1\r\nHost: localhost:%d\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\
       Sec-WebSocket-Key: %s\r\nSec-WebSocket-Version: 13\r\n\r\n"
      path port key
  in
  Eio.Flow.copy_string req (flow :> _ Eio.Flow.sink);
  let r = Eio.Buf_read.of_flow (flow :> _ Eio.Flow.source) ~max_size:(64 * 1024 * 1024) in
  let status = Eio.Buf_read.line r in
  if not (Hunt_unit.contains status "101") then fail "ws handshake failed: %s" status;
  let rec drain () = match Eio.Buf_read.line r with "" -> () | _ -> drain () in
  drain ();
  { sink = (flow :> Eio.Flow.sink_ty Eio.Resource.t); r }

let ws_send ws (s : string) =
  let n = String.length s in
  let b = Buffer.create (n + 8) in
  Buffer.add_char b '\x81'; (* FIN + text opcode *)
  if n < 126 then Buffer.add_char b (Char.chr (0x80 lor n))
  else if n < 65536 then begin
    Buffer.add_char b (Char.chr (0x80 lor 126));
    Buffer.add_char b (Char.chr ((n lsr 8) land 0xff));
    Buffer.add_char b (Char.chr (n land 0xff))
  end
  else begin
    Buffer.add_char b (Char.chr (0x80 lor 127));
    for i = 7 downto 0 do Buffer.add_char b (Char.chr ((n lsr (i * 8)) land 0xff)) done
  end;
  Buffer.add_string b "\x00\x00\x00\x00"; (* mask key = 0 → masked payload == payload *)
  Buffer.add_string b s;
  Eio.Flow.copy_string (Buffer.contents b) ws.sink

(* read one logical message, reassembling fragments and skipping control frames *)
let ws_recv ws : string =
  let byte () = Char.code (Eio.Buf_read.take 1 ws.r).[0] in
  let buf = Buffer.create 256 in
  let rec loop () =
    let b0 = byte () in
    let fin = b0 land 0x80 <> 0 and opcode = b0 land 0x0f in
    let b1 = byte () in
    let masked = b1 land 0x80 <> 0 and len0 = b1 land 0x7f in
    let len =
      if len0 < 126 then len0
      else if len0 = 126 then (let s = Eio.Buf_read.take 2 ws.r in (Char.code s.[0] lsl 8) lor Char.code s.[1])
      else begin
        let s = Eio.Buf_read.take 8 ws.r in
        let v = ref 0 in
        for i = 0 to 7 do v := (!v lsl 8) lor Char.code s.[i] done;
        !v
      end
    in
    let mask = if masked then Eio.Buf_read.take 4 ws.r else "" in
    let payload = Eio.Buf_read.take len ws.r in
    let payload =
      if masked then String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code mask.[i land 3])) payload
      else payload
    in
    match opcode with
    | 0x8 -> fail "ws closed by browser"
    | 0x9 | 0xA -> loop () (* ping / pong — ignore for a short-lived driver *)
    | _ -> Buffer.add_string buf payload; if fin then Buffer.contents buf else loop ()
  in
  loop ()

(* ----------------------------------------------------------------- CDP commands *)
type t = {
  ws : ws;
  mutable id : int;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  timeout : float;                                            (* per-command round-trip bound *)
  pending : (int, (J.t, string) result Eio.Promise.u) Hashtbl.t; (* in-flight command id -> resolver *)
  mutable closed : bool;
  mutable handlers : (string * (J.t -> unit)) list;          (* event method -> handler (params) *)
}

(* A single daemon reader fiber owns the socket and DISPATCHES every message: a reply
   resolves the matching command promise; an event is delivered to all registered handlers.
   This is what lets us track navigation/context events continuously instead of skipping
   them — the basis for deterministic, race-free synchronisation. Callers never read the
   socket directly, so there is exactly one reader and no interleaving. *)
let attach ~sw ?(timeout = 15.0) ws clock =
  let t = { ws; id = 0; clock; timeout; pending = Hashtbl.create 32; closed = false; handlers = [] } in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        match (try Some (ws_recv ws) with End_of_file | Eio.Io _ | Protocol_error _ -> None) with
        | None ->
          (* the browser is gone: so is every answer still expected *)
          t.closed <- true;
          Hashtbl.iter (fun _ u -> Eio.Promise.resolve u (Error "the browser closed the connection")) t.pending;
          Hashtbl.reset t.pending;
          `Stop_daemon
        | Some raw ->
          (match (try J.from_string raw with _ -> `Null) with
           | `Assoc f -> (
             match List.assoc_opt "id" f with
             | Some (`Int i) -> (
               match Hashtbl.find_opt t.pending i with
               | None -> ()
               | Some u ->
                 Hashtbl.remove t.pending i;
                 (match List.assoc_opt "error" f with
                  | Some e -> Eio.Promise.resolve u (Error (match e with `Assoc f -> (match List.assoc_opt "message" f with Some (`String m) -> m | _ -> J.to_string e) | _ -> J.to_string e))
                  | None -> Eio.Promise.resolve u (Ok (match List.assoc_opt "result" f with Some r -> r | None -> `Null))))
             | _ -> (
               match List.assoc_opt "method" f with
               | Some (`String m) ->
                 let p = match List.assoc_opt "params" f with Some p -> p | None -> `Null in
                 List.iter (fun (meth, h) -> if meth = m then h p) t.handlers
               | _ -> ()))
           | _ -> ());
          loop ()
      in
      loop ());
  t

(* register a persistent handler for a CDP event method (handlers fire on the reader fiber) *)
let on t meth (h : J.t -> unit) = t.handlers <- (meth, h) :: t.handlers

let call ?timeout t meth params : J.t =
  if t.closed then fail "%s: the browser is gone" meth;
  let tmo = match timeout with Some x -> x | None -> t.timeout in
  t.id <- t.id + 1;
  let id = t.id in
  let p, u = Eio.Promise.create () in
  Hashtbl.replace t.pending id u;
  let fields =
    [ ("id", `Int id); ("method", `String meth); ("params", params) ]
  in
  ws_send t.ws (J.to_string (`Assoc fields));
  match Eio.Time.with_timeout t.clock tmo (fun () -> Ok (Eio.Promise.await p)) with
  | Ok (Ok r) -> r
  | Ok (Error e) -> fail "%s: %s" meth e
  | Error `Timeout -> Hashtbl.remove t.pending id; fail "%s timed out after %.0fs (browser unresponsive)" meth tmo

(* reading JSON: what is not there is `Null, or nothing of its type *)
let field k : J.t -> J.t = function `Assoc f -> Option.value (List.assoc_opt k f) ~default:`Null | _ -> `Null
let path keys j = List.fold_left (fun j k -> field k j) j keys
let string = function `String s -> s | _ -> ""
let int = function `Int i -> i | `Float f -> int_of_float f | _ -> 0
