(* One fiber reads; what it read waits in a queue. So a ping is answered while the test does something else, and a wait that
   runs out leaves no half-read frame behind. *)

type event = Message of string | Closed of int * string | Failed of string

type t = { writer : Ws_wire.writer; events : event Eio.Stream.t; mutable over : event option; protocol : string option }

let write = Ws_wire.write

let connect ~sw ~net ?headers ?protocols address =
  let response, writer, reader = Ws_wire.open_ ~sw ~net ?headers ?protocols (Url.parse address) in
  let events = Eio.Stream.create max_int in
  let control = function Ws_wire.Ping s -> write writer (Pong s) | _ -> () in
  let rec listen () =
    match Ws_wire.read ~take:(fun n -> Eio.Buf_read.take n reader) ~masked:false ~control with
    | Text s | Binary s -> Eio.Stream.add events (Message s); listen ()
    | (Ping _ | Pong _) as c -> control c; listen ()
    | Close (code, reason) ->
      Eio.Stream.add events (Closed (code, reason));
      (try write writer (Close (code, "")) with Eio.Io _ -> ())
    | exception (End_of_file | Eio.Io _) -> Eio.Stream.add events (Closed (1006, ""))
    | exception Ws_wire.Broken m -> Eio.Stream.add events (Failed m)
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> listen (); `Stop_daemon);
  { writer; events; over = None; protocol = Http_client.find "sec-websocket-protocol" response.headers }

let protocol t = t.protocol

let send ?(binary = false) t s =
  try write t.writer (if binary then Binary s else Text s)
  with Eio.Io _ -> failwith "the connection is closed, nothing can be sent"

(* what ended the connection is the answer to every later question too *)
let next ~within t =
  match t.over with
  | Some e -> Some e
  | None ->
    let e = Eio.Fiber.first (fun () -> Some (Eio.Stream.take t.events)) (fun () -> Eio_unix.sleep within; None) in
    (match e with Some (Closed _ | Failed _) -> t.over <- e | _ -> ());
    e

let because code reason = Printf.sprintf "%d%s" code (if reason = "" then "" else ", " ^ reason)
let broke m = failwith ("the server broke the WebSocket protocol: " ^ m)

let receive ?(within = 5.) t =
  match next ~within t with
  | Some (Message s) -> s
  | Some (Closed (code, reason)) -> failwith (Printf.sprintf "no message: the server closed the connection (%s)" (because code reason))
  | Some (Failed m) -> broke m
  | None -> failwith (Printf.sprintf "no message arrived within %g s" within)

let quiet ?(during = 0.1) t =
  match next ~within:during t with
  | None -> ()
  | Some (Message s) -> failwith ("a message arrived, and none should have: " ^ Expect.preview s)
  | Some (Closed (code, reason)) -> failwith (Printf.sprintf "the server closed the connection (%s)" (because code reason))
  | Some (Failed m) -> broke m

let closed ?(within = 5.) t =
  let deadline = Hunt_unit.Moment.passed () +. within in
  let rec wait () =
    match next ~within:(Float.max 0. (deadline -. Hunt_unit.Moment.passed ())) t with
    | Some (Message _) -> wait ()
    | Some (Closed (code, reason)) -> (code, reason)
    | Some (Failed m) -> broke m
    | None -> failwith (Printf.sprintf "the server did not close the connection within %g s" within)
  in
  wait ()

let close ?(code = 1000) ?(reason = "") t = try write t.writer (Close (code, reason)) with Eio.Io _ -> ()
