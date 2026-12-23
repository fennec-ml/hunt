(** The limit of a wait, in seconds of a computer of today.

    A small board, an emulated machine or one that does ten other things needs longer for the same. So at half time and at the end
    hunt looks how slow this machine is just now ({!Hunt_unit.Slowness}): one that is five times slower has five times as long, and
    is asked again when that is over. A machine as fast as usual waits as long as it was told to:
    {[
      match Limit.within 5. (fun () -> Eio.Promise.await answer) with
      | Ok v -> v
      | Error slow -> failwith ("no answer within 5 s" ^ slow)
    ]} *)

(** [within s f] is [f ()], or an [Error] when the time is over: what the message says of a slow machine, or [""]. *)
val within : float -> (unit -> 'a) -> ('a, string) result

(** Look again and again, until there is something. *)
val until : float -> (unit -> 'a option) -> ('a, string) result

(** Try again until it stops raising, for [within] seconds (default 5), then fail with the last reason. *)
val eventually : ?within:float -> ?interval:float -> (unit -> 'a) -> 'a

(** How many times slower than usual this machine is, now ({!Hunt_unit.Slowness.now}, one look for all that ask at once). *)
val slowness : ?during:float -> unit -> float

(** {1 For a wait in several parts} *)

type t

val start : float -> t

(** {!within}, for what is left of it. *)
val before : t -> (unit -> 'a) -> ('a, string) result

(** [f ()], where another keeps the time, the browser say, and asks {!left} for it: what passes while the whole machine stands still
    does not count. *)
val beside : t -> (unit -> 'a) -> 'a

(** Whether the time is over. It says so only after one more look at what you wait for. *)
val over : t -> bool

(** Seconds, 0 when it is over. *)
val left : t -> float

(** Wait a little for the next look. *)
val rest : t -> float -> unit

(** What the message says of a slow machine, or [""]. *)
val words : t -> string
