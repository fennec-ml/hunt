(** A response read while it is still being written: server-sent events, a long poll, a log that goes on.

    {[
      let%http "progress is told as it happens" = fun () ->
        stream "/jobs/1/events" (fun s ->
            post "/jobs/1/start";
            Hunt.Unit.check_eq "first" ~expected:"started" ~got:(Hunt.Stream.event s).data;
            ignore (Hunt.Stream.event ~within:10. s))
    ]}

    Opened with {!Http.stream}. Each wait fails when nothing comes [within] seconds (default 5), or the response ends. *)

type t

(** A server-sent event; its name is ["message"] unless the server gives one. Comments are passed over. *)
type event = { event : string; data : string; id : string option }

val event : ?within:float -> t -> event

(** The next line, without its end. *)
val line : ?within:float -> t -> string

(** What has come and was not read yet, or else what comes next. *)
val chunk : ?within:float -> t -> string

(** Everything up to the end of the response. *)
val rest : ?within:float -> t -> string

(** Nothing comes for this many seconds (default 0.1). *)
val quiet : ?during:float -> t -> unit

(**/**)

(* [read] gives the next bytes, or raises End_of_file *)
val make : sw:Eio.Switch.t -> (unit -> string) -> t
