(** Programs a test starts: each in a session of its own, its output in a file (so no pipe can fill up and
    block it), and everything it started gone when the test is, even if the runner is interrupted. *)

type writer = No_writer | To_pipe of Unix.file_descr | To_terminal of Unix.file_descr * bool Atomic.t

type clock
type t = { clock : clock option; pid : int; argv : string list; log : string; mutable input : writer; mutable status : Unix.process_status option; mutable read : string }

(** What it reads: nothing, this text, or what {!send} gives it, through a pipe or a terminal (then its output goes there too). *)
type input = Nothing | Text of string | Pipe | Terminal

(** Start a command. [at_time] is what it takes for now, as in {!Hunt_unit.at_time}, else
    what [HUNT_NOW] says. [env] goes over the inherited environment; stdout and stderr go to [log], stderr to [errors] if given. Raises
    [Failure] when it cannot be started. *)
val start : ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?input:input -> ?errors:string -> log:string -> string list -> t

(** The file of the program with this name, on our PATH. *)
val on_path : string -> string option

(** Whether this file is a program. *)
val executable : string -> bool

(** Its time of day goes on by so many seconds. Raises [Failure] when it has this machine's. *)
val advance : t -> float -> unit

(** How far its time of day is from the real one, in nanoseconds, if it has one of its own. *)
val moved : t -> int option

(** Raises [Failure] when it was to have a clock of its own, and did not take it. Once it runs. *)
val clock_arrived : t -> unit

val macos : bool Lazy.t

(** How it ended; [None] while it runs. *)
val status : t -> Unix.process_status option

(** In words: "exit code 2", "a signal, SIGSEGV". *)
val ending : Unix.process_status -> string

val alive : t -> bool

(** What it printed so far. *)
val output : t -> string

(** It may take its time to read this. The text is given up when nothing of it was read for so many seconds (default 30). *)
val send : ?within:float -> t -> string -> unit

val close_input : t -> unit

(** Signal the program itself. *)
val signal : t -> int -> unit

(** Ask the whole session to end, for [grace] seconds (default 2), then make it. *)
val stop : ?grace:float -> t -> unit

(** Make the whole session end, now. One that does not within so many seconds (default 10) is left alone, with a word about it. *)
val kill : ?within:float -> t -> unit

(** The end of a long text. *)
val tail : ?max:int -> string -> string
