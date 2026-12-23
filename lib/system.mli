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
    current folder, then beside the test program. Nothing waits by sleeping: each wait has a condition and a limit, which is as
    much longer on a slow machine as that is slower.

    The files of a runner's tests run side by side, as many as the machine has room for, and the scenarios of one file one after
    another. So take a port from {!free_port}; scenarios that need the same fixed one belong in one file. *)

(** A scenario's folder and the programs it started. *)
type sandbox

(** A wait ran out; the text says for what. *)
exception Timeout of string

(** Register a scenario without the ppx. A [manual] one runs only with [--manual] ([let%system_manual]). *)
val test : ?manual:bool -> string -> (sandbox -> unit) -> unit

val check : string -> bool -> unit

(** {!Hunt_unit.median_ms}: [check "starts fast" (median_ms (fun () -> succeed sb [ "../bin/tool.exe"; "--version" ]) < 30.)] *)
val median_ms : ?runs:int -> (unit -> 'a) -> float

include module type of Hunt_unit.Text

(** {1 Files} *)

(** The scenario's folder. *)
val dir : sandbox -> string

(** Paths below are relative to it, unless absolute. *)

(** Creates the folders on the way. *)
val write : sandbox -> string -> string -> unit

val read : sandbox -> string -> string
val exists : sandbox -> string -> bool

(** [copy sb "fixtures/shop" "shop"]: a file or a whole folder from beside the tests ([(deps (source_tree fixtures))]) into the
    scenario's, to be changed freely. *)
val copy : sandbox -> string -> string -> unit

(** A file or a whole folder; it may be gone already. *)
val rm : sandbox -> string -> unit

(** [with_edit sb path change f] rewrites a file while [f] runs, then puts it back, whatever happens. *)
val with_edit : sandbox -> string -> (string -> string) -> (unit -> 'a) -> 'a

(** {1 Commands} *)

type result = { status : Unix.process_status; output : string;  (** stdout and stderr, as they came *) ms : float }

(** Run to the end, at most [timeout] seconds (default 120). [env] goes over the inherited environment; [cwd] is the
    sandbox by default. It reads [stdin], or nothing. With [stderr] what it says there goes to that file, as [2>errors.txt]
    does, and [output] is stdout alone. With [at_time], ["2026-12-31"] or ["2026-12-31T23:59"], it is then for the program, and
    goes on from there. *)
val run_cmd : sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?stderr:string -> ?timeout:float -> string list -> result

(** {!run_cmd} that must exit 0; its output. *)
val succeed :
  sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?stderr:string -> ?timeout:float -> string list -> string

(** {!run_cmd} that must not: any exit code but 0, or this [code]; its output. *)
val refuse :
  sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?stdin:string -> ?stderr:string -> ?timeout:float -> ?code:int -> string list -> string

(** {1 Programs that keep running} *)

type proc

(** What a program reads: nothing (the default), this text, or what {!send} gives it, through a pipe or a terminal. In a
    terminal of 80 columns it does what it does for a person: asks, colours, redraws. *)
type input = Nothing | Text of string | Pipe | Terminal

val spawn : sandbox -> ?at_time:string -> ?env:(string * string) list -> ?cwd:string -> ?input:input -> ?stderr:string -> string list -> proc

(** Type this:
    {[
      let p = spawn sb ~input:Terminal [ "../bin/tool.exe"; "init" ] in
      wait_output p "Name of the project?";
      send p "dune\n"
    ]}
    A program that reads nothing for 30 seconds, though there is more than its pipe holds, fails the test. *)
val send : proc -> string -> unit

(** The time of day goes on by so many seconds, for a program started with [at_time]: what it would do in an hour, if it looks at
    the clock again. *)
val advance : proc -> float -> unit

(** Nothing more will come; in a terminal, Control-D. *)
val close_input : proc -> unit

(** What it printed so far. *)
val output : proc -> string

val pid : proc -> int
val alive : proc -> bool
val signal : proc -> int -> unit

(** End it and everything it started: asked first, then killed. *)
val stop : proc -> unit

(** {1 Waiting}

    For [timeout] seconds, 10 or 30 of them by default. *)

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

(** One request to this port on localhost. [host] is the Host header only. For more than a look,
    [Hunt.Http.as_ (Hunt.Http.client ~at:(Printf.sprintf "http://localhost:%d" port) ())] has everything an HTTP test has. *)
val request : ?host:string -> ?headers:(string * string) list -> ?meth:string -> ?body:string -> int -> string -> response

val header : response -> string -> string option

(** A field of a JSON body, by dotted path, as text. *)
val json_field : response -> string -> string option

(**/**)

module Ppx : sig
  val test : Hunt_unit.case -> (sandbox -> unit) -> unit
  val manual : Hunt_unit.case -> (sandbox -> unit) -> unit
end
