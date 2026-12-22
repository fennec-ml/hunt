(* one fiber reads, as for a WebSocket: a wait that runs out loses nothing *)
type t = { coming : string option Eio.Stream.t; mutable unread : string; mutable over : bool }
type event = { event : string; data : string; id : string option }

let make ~sw read =
  let coming = Eio.Stream.create max_int in
  let rec go () =
    match read () with
    | s -> Eio.Stream.add coming (Some s); go ()
    | exception (End_of_file | Eio.Io _ | Failure _) -> Eio.Stream.add coming None
  in
  Eio.Fiber.fork_daemon ~sw (fun () -> go (); `Stop_daemon);
  { coming; unread = ""; over = false }

let ended t = failwith ("the response ended" ^ if t.unread = "" then "" else ", with this left: " ^ Expect.preview t.unread)

(* until [take] finds what it wants in what is unread; at the end, [finally] *)
let until ?(within = 5.) ~what ~finally t take =
  let deadline = Hunt_unit.Moment.passed () +. within in
  let rec go () =
    match take t.unread with
    | Some (v, used) -> t.unread <- String.sub t.unread used (String.length t.unread - used); v
    | None when t.over -> finally t
    | None -> (
      let left = Float.max 0. (deadline -. Hunt_unit.Moment.passed ()) in
      match Eio.Fiber.first (fun () -> Some (Eio.Stream.take t.coming)) (fun () -> Eio_unix.sleep left; None) with
      | Some (Some s) -> t.unread <- t.unread ^ s; go ()
      | Some None -> t.over <- true; go ()
      | None -> failwith (Printf.sprintf "%s did not come within %g s%s" what within (if t.unread = "" then "" else ", only: " ^ Expect.preview t.unread)))
  in
  go ()

let take_line ?(from = 0) s =
  Option.map
    (fun i -> (String.sub s from (if i > from && s.[i - 1] = '\r' then i - 1 - from else i - from), i + 1))
    (String.index_from_opt s from '\n')

let line ?within t = until ?within ~what:"a line" ~finally:ended t take_line

(* an event is the lines up to an empty one; one without data is none *)
let rec take_event ?(from = 0) s =
  let rec lines from acc = match take_line ~from s with None -> None | Some ("", next) -> Some (List.rev acc, next) | Some (l, next) -> lines next (l :: acc) in
  Option.bind (lines from []) (fun (lines, next) ->
      let field l =
        match String.index_opt l ':' with
        | None -> (l, "")
        | Some i ->
          let v = String.sub l (i + 1) (String.length l - i - 1) in
          (String.sub l 0 i, if String.starts_with ~prefix:" " v then String.sub v 1 (String.length v - 1) else v)
      in
      let fields = List.map field lines in
      match List.filter_map (fun (k, v) -> if k = "data" then Some v else None) fields with
      | [] -> take_event ~from:next s
      | data -> Some ({ event = Option.value (List.assoc_opt "event" fields) ~default:"message"; data = String.concat "\n" data; id = List.assoc_opt "id" fields }, next))

let event ?within t = until ?within ~what:"an event" ~finally:ended t (fun s -> take_event s)
let chunk ?within t = until ?within ~what:"anything" ~finally:ended t (fun s -> if s = "" then None else Some (s, String.length s))

let rest ?within t =
  until ?within ~what:"the end of the response" t (fun _ -> None) ~finally:(fun t -> let s = t.unread in t.unread <- ""; s)

let quiet ?(during = 0.1) t =
  match chunk ~within:during t with
  | s -> failwith ("something came, and nothing should have: " ^ Expect.preview s)
  | exception Failure _ when not t.over -> ()

let%test "events" =
  take_event ": hello\n\nevent: tick\r\nid: 7\r\ndata: one\r\ndata:two\r\n\r\ndata: x" = Some ({ event = "tick"; data = "one\ntwo"; id = Some "7" }, 52)
  && take_event "data: x\n" = None
