(** Write tests of whole programs, as a shell script would write them, with types and without its leaks.

    {[
      open Hunt.System

      let%system "the server lets go of its port when killed" = fun sb ->
        let port = free_port sb in
        let server = spawn sb [ "../bin/server.exe"; "--port"; string_of_int port ] in
        wait_ready server ~port ();
        signal server Sys.sigkill;
        wait_until (fun () -> not (port_open port))
    ]}

    Each scenario has a folder of its own. When it ends, however it ends, everything it started is killed, what those
    programs started included, and the folder is removed ([HUNT_KEEP_FAILED=1] keeps a failed one's). A failure
    prints the output of its programs.

    A command is a list of arguments, never a line for a shell. A relative path to a program is looked for in the
    current folder, then beside the test program. Nothing waits by sleeping: each wait has a condition and a limit. *)

(** A scenario's folder and the programs it started. *)
type sandbox

(** A wait ran out; the text says for what. *)
exception Timeout of string

(** Register a scenario without the ppx. A [manual] one runs only with [--manual] ([let%system_manual]). *)
val test : ?manual:bool -> string -> (sandbox -> unit) -> unit

val check : string -> bool -> unit

include module type of Hunt_unit.Text

(** {1 Files} *)

(** The scenario's folder. *)
val dir : sandbox -> string

(** Paths below are relative to it, unless absolute. *)

(** Creates the folders on the way. *)
val write : sandbox -> string -> string -> unit

val read : sandbox -> string -> string
val exists : sandbox -> string -> bool

(** A file or a whole folder; it may be gone already. *)
val rm : sandbox -> string -> unit

(** [with_edit sb path change f] rewrites a file while [f] runs, then puts it back, whatever happens. *)
val with_edit : sandbox -> string -> (string -> string) -> (unit -> 'a) -> 'a

(** {1 Commands} *)

type result = { status : Unix.process_status; output : string;  (** stdout and stderr *) ms : float }

(** Run to the end, at most [timeout] seconds (default 120). [env] goes over the inherited environment; [cwd] is the
    sandbox by default. *)
val run_cmd : sandbox -> ?env:(string * string) list -> ?cwd:string -> ?timeout:float -> string list -> result

(** {!run_cmd} that must exit 0; its output. *)
val succeed : sandbox -> ?env:(string * string) list -> ?cwd:string -> ?timeout:float -> string list -> string

(** {1 Programs that keep running} *)

type proc

val spawn : sandbox -> ?env:(string * string) list -> ?cwd:string -> string list -> proc

(** What it printed so far. *)
val output : proc -> string

val pid : proc -> int
val alive : proc -> bool
val signal : proc -> int -> unit

(** End it and everything it started: asked first, then killed. *)
val stop : proc -> unit

(** {1 Waiting} *)

val wait_output : proc -> ?timeout:float -> string -> unit

(** Until the port accepts connections. Fails at once if the program ends. *)
val wait_ready : proc -> port:int -> ?timeout:float -> unit -> unit

val wait_exit : proc -> ?timeout:float -> unit -> Unix.process_status
val wait_port : ?timeout:float -> int -> unit
val wait_until : ?timeout:float -> (unit -> bool) -> unit

(** {1 Ports} *)

(** A port nothing uses. *)
val free_port : sandbox -> int

val port_open : int -> bool

(** {1 Asking a server} *)

type response = Http_client.response = { status : int; headers : (string * string) list; body : string }

(** One request to this port on localhost. [host] is the Host header only. *)
val request : ?host:string -> ?headers:(string * string) list -> ?meth:string -> ?body:string -> int -> string -> response

val header : response -> string -> string option

(** A field of a JSON body, by dotted path, as text. *)
val json_field : response -> string -> string option

(**/**)

module Ppx : sig
  val test : Hunt_unit.case -> (sandbox -> unit) -> unit
  val manual : Hunt_unit.case -> (sandbox -> unit) -> unit
end
