(* A Chrome DevTools Protocol client on Eio: a WebSocket to the browser's debug port, and JSON commands over it. One fiber reads the socket and hands out everything that arrives, replies by their id and events to
   their handlers, so any number of fibers can have a command under way. Every command has a limit: a browser that died is
   an error, not a wait. *)

module J = Yojson.Safe

exception Protocol_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Protocol_error s)) fmt

(* ----------------------------------------------------------------- the connection *)
type ws = { sink : Eio.Flow.sink_ty Eio.Resource.t; r : Eio.Buf_read.t }

let ws_connect ~sw net ~port ~path : ws =
  let _, sink, r = Ws_wire.open_ ~sw ~net (Url.parse (Printf.sprintf "ws://127.0.0.1:%d%s" port path)) in
  { sink; r }

let ws_send ws s = Ws_wire.write ws.sink (Text s)

let rec ws_recv ws =
  match Ws_wire.read ~take:(fun n -> Eio.Buf_read.take n ws.r) ~masked:false ~control:ignore with
  | Text s | Binary s -> s
  | Ping _ | Pong _ -> ws_recv ws
  | Close _ -> fail "the browser closed the connection"
  | exception Ws_wire.Broken m -> fail "%s" m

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
