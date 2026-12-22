(** What a run prints: one look for every kind of test.

    A terminal gets colour and one status line, redrawn in place, that names what is running. A log gets plain
    lines and no cursor control. *)

type t

(** [emit] takes each finished chunk; it must not yield. *)
val create : ?emit:(string -> unit) -> unit -> t

(** One scenario's lines. *)
type section

(** Run a scenario. With [together], its lines appear as one block when it is done, for runs where several
    scenarios are under way. *)
val section : t -> together:bool -> string -> (section -> 'a) -> 'a

val heading : section -> ?note:string -> string -> unit
val note : section -> string -> unit

(** One result: printed, counted and kept for the report file. [grep] is what selects it again, where that is
    not its own name. *)
val case : section -> tier:string -> ?grep:string -> case:Hunt_unit.case -> ms:float -> Hunt_unit.Report.outcome -> unit

(** Tests left out because they run only when asked for, by tier. *)
val manual : t -> (string * Hunt_unit.case) list -> unit

(** An instance of the app was ready after so long. *)
val app_started : t -> ms:float -> unit

val failed : t -> bool

(** The closing lines: the count, and how to run each failure again. *)
val finish : t -> unit

(** The command that runs one test again: [HUNT_RERUN] if a wrapper set it, else this program, from the workspace's folder. *)
val rerun : string -> string
