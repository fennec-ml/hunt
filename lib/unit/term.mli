(** What the output device can show, and the few ways hunt prints to it. Every caliber uses these, so
    they look like one tool.

    Honoured: [NO_COLOR], [FORCE_COLOR], [CLICOLOR_FORCE], [TERM=dumb], the locale (for unicode),
    [COLUMNS], and [HUNT_ASCII]. *)

type caps = {
  color : bool;
  unicode : bool;
  status : bool;  (** a real terminal: a line may be redrawn in place *)
  width : int;
}

(** Look at the environment and stdout. *)
val detect : unit -> caps

(** The capabilities in force: {!set}'s, else {!detect}'s, kept from the first call. *)
val caps : unit -> caps

val set : caps -> unit

type style = Bold | Dim | Red | Green | Yellow | Bad

(** The text in a style, where colour is on. *)
val paint : style -> string -> string

(** {!paint}, with the decision passed in. *)
val paint_if : bool -> style -> string -> string

val glyph : unicode:string -> ascii:string -> string

(** [(3.1ms)] *)
val millis : float -> string

(** Write a chunk whole and flush, so concurrent tests never split a line. *)
val out : string -> unit

(** ["✓"] or ["✗"], or in words *)
val mark : ok:bool -> string

(** ["  ✓  name (3.1ms) (file.ml:12)\n"] *)
val verdict_line : ok:bool -> ?at:string -> string -> float -> string

(** A failure's detail, set under its verdict line. *)
val indent : string -> string
