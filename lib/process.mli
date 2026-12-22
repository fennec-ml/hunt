(** Programs a test starts: each in a session of its own, its output in a file (so no pipe can fill up and
    block it), and everything it started gone when the test is, even if the runner is interrupted. *)

type writer = No_writer | To_pipe of Unix.file_descr | To_terminal of Unix.file_descr * bool Atomic.t

type t = { pid : int; argv : string list; log : string; mutable input : writer; mutable status : Unix.process_status option; mutable read : string }

(** What it reads: nothing, this text, or what {!send} gives it, through a pipe or a terminal (then its output goes there too). *)
type input = Nothing | Text of string | Pipe | Terminal

(** Start a command. [env] goes over the inherited environment; stdout and stderr go to [log], stderr to [errors] if given. Raises
    [Failure] when it cannot be started. *)
val start : ?env:(string * string) list -> ?cwd:string -> ?input:input -> ?errors:string -> log:string -> string list -> t

(** How it ended; [None] while it runs. *)
val status : t -> Unix.process_status option

val alive : t -> bool

(** What it printed so far. *)
val output : t -> string

val send : t -> string -> unit
val close_input : t -> unit

(** Signal the program itself. *)
val signal : t -> int -> unit

(** Ask the whole session to end, then make it. [sleep] waits without blocking other tests. *)
val stop : ?grace:float -> sleep:(float -> unit) -> t -> unit

(** Make the whole session end, now. *)
val kill : t -> unit

(** The end of a long text. *)
val tail : ?max:int -> string -> string

(** Remove a file or a whole folder; it may be gone already. *)
val remove : string -> unit
