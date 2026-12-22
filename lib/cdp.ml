(* A client of the Chrome DevTools Protocol: JSON commands and events over one WebSocket to the browser. The browser itself
   and each of its pages is a session on it. One fiber reads the socket and hands out what arrives, replies by their id and
   events to their session's handlers, so any number of fibers can have a command under way. Every command has a limit: a
   browser that died is an error, not a wait. *)

module J = Yojson.Safe

exception Protocol_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Protocol_error s)) fmt

(* reading JSON: what is not there is `Null, or nothing of its type *)
let field k : J.t -> J.t = function `Assoc f -> Option.value (List.assoc_opt k f) ~default:`Null | _ -> `Null
let path keys j = List.fold_left (fun j k -> field k j) j keys
let string = function `String s -> s | _ -> ""
let int = function `Int i -> i | `Float f -> int_of_float f | _ -> 0

type t = {
  connection : connection;
  session : string;  (* "" is the browser itself *)
  handlers : (string, J.t -> unit) Hashtbl.t;
  mutable held : bool;
  over : unit Eio.Promise.t * unit Eio.Promise.u;  (* the page was closed, or the browser is gone *)
}

and connection = {
  sw : Eio.Switch.t;
  writer : Ws_wire.writer;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  mutable id : int;
  pending : (int, (J.t, string) result Eio.Promise.u) Hashtbl.t;
  sessions : (string, t) Hashtbl.t;
}

let open_session ?(held = false) connection session =
  let t = { connection; session; held; handlers = Hashtbl.create 8; over = Eio.Promise.create () } in
  Hashtbl.replace connection.sessions session t;
  t

let end_session t =
  Hashtbl.remove t.connection.sessions t.session;
  ignore (Eio.Promise.try_resolve (snd t.over) ())

let on t event handler = Hashtbl.replace t.handlers event handler

let deliver connection message =
  match field "id" message with
  | `Int id ->
    Option.iter
      (fun reply ->
        Hashtbl.remove connection.pending id;
        Eio.Promise.resolve reply
          (match field "error" message with `Null -> Ok (field "result" message) | e -> Error (match field "message" e with `String m -> m | _ -> J.to_string e)))
      (Hashtbl.find_opt connection.pending id)
  | _ ->
    let event = string (field "method" message) and params = field "params" message in
    let session s = Hashtbl.find_opt connection.sessions (string (field "sessionId" s)) in
    if event = "Target.detachedFromTarget" then Option.iter end_session (session params)
    else Option.iter (fun t -> Option.iter (fun handle -> handle params) (Hashtbl.find_opt t.handlers event)) (session message)

let connect ~sw ~net ~clock ~port ~path =
  let _, writer, reader = Ws_wire.open_ ~sw ~net (Url.parse (Printf.sprintf "ws://127.0.0.1:%d%s" port path)) in
  let connection = { sw; writer; clock; id = 0; pending = Hashtbl.create 32; sessions = Hashtbl.create 32 } in
  let browser = open_session connection "" in
  let rec listen () =
    match Ws_wire.read ~take:(fun n -> Eio.Buf_read.take n reader) ~masked:false ~control:ignore with
    | Text s | Binary s -> deliver connection (J.from_string s); listen ()
    | Ping _ | Pong _ -> listen ()
    | Close _ | (exception (End_of_file | Eio.Io _ | Ws_wire.Broken _)) ->
      Hashtbl.iter (fun _ reply -> Eio.Promise.resolve reply (Error "the browser closed the connection")) connection.pending;
      Hashtbl.reset connection.pending;
      List.iter end_session (List.of_seq (Hashtbl.to_seq_values connection.sessions))
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> listen (); `Stop_daemon);
  browser

(* writes the command at once; the function it returns waits for the answer *)
let send ?(timeout = 15.) t name args =
  let c = t.connection in
  if Eio.Promise.is_resolved (fst t.over) then fail "%s: %s is gone" name (if t.session = "" then "the browser" else "the page");
  c.id <- c.id + 1;
  let id = c.id in
  let answer, reply = Eio.Promise.create () in
  Hashtbl.replace c.pending id reply;
  let session = if t.session = "" then [] else [ ("sessionId", `String t.session) ] in
  let or_gone f = try f () with Eio.Io _ -> Hashtbl.remove c.pending id; fail "%s: the browser closed the connection" name in
  or_gone (fun () -> Ws_wire.write c.writer (Text (J.to_string (`Assoc ([ ("id", `Int id); ("method", `String name); ("params", `Assoc args) ] @ session)))));
  (* a page that is closed does not answer any more *)
  let asked () = Eio.Fiber.first (fun () -> Eio.Promise.await answer) (fun () -> Eio.Promise.await (fst t.over); Eio.Fiber.yield (); Error "the page was closed") in
  fun () ->
    match Fun.protect ~finally:(fun () -> Hashtbl.remove c.pending id) (fun () -> Eio.Time.with_timeout c.clock timeout (fun () -> Ok (asked ()))) with
    | Ok (Ok r) -> r
    | Ok (Error e) -> fail "%s: %s" name e
    | Error `Timeout -> fail "%s: no answer from the browser within %.0f s" name timeout

(* A page can be held at its very start. It carries out what it was told before it does anything of its own, but a page that
   does not run may not answer either: orders are only sent, and the first question lets it go. *)
let release t =
  if t.held then begin
    t.held <- false;
    let _answer : unit -> J.t = send t "Runtime.runIfWaitingForDebugger" [] in
    ()
  end

let call ?timeout t name args = release t; send ?timeout t name args ()

let tell t name args =
  let answer = send t name args in
  if not t.held then ignore (answer ())

(* for a handler of events, which must not wait: it would wait for itself *)
let meanwhile t f = Eio.Fiber.fork_daemon ~sw:t.connection.sw (fun () -> (try f () with Protocol_error _ -> ()); `Stop_daemon)

let attach browser target =
  let r = call browser "Target.attachToTarget" [ ("targetId", `String target); ("flatten", `Bool true) ] in
  open_session browser.connection (string (field "sessionId" r))

let await_over t = Eio.Promise.await (fst t.over)
