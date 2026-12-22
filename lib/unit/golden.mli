(** Goldens: output kept beside its test, compared on every run and accepted by a command.

    The short form lives in the source. Write the test without its answer:
    {[
      let%golden "a receipt" = Receipt.to_string sample
    ]}
    then [dune promote] writes [\[@@is {|…|}\]] under it, and rewrites it whenever you accept a change.
    A golden of several lines is a block indented with the code: its margin and trailing newline do not
    count.

    For anything long, {!val-file} keeps it in a file of its own. *)

(** [file "receipt.html" html] compares with that file, next to the test. A first or changed answer
    fails, with a diff; [HUNT_UPDATE=1 dune test] writes it to the source tree. List the files in the
    stanza, so dune knows to run the test again when one changes: [(deps (glob_files *.html))]. *)
val file : string -> string -> unit

(** Whether this run accepts what it sees ([HUNT_UPDATE=1]). *)
val updating : unit -> bool

(**/**)

exception Mismatch of { expected : string option; got : string; how : string }

(* what accepts an inline golden in this runner *)
val accept : string ref

val inline : file:string -> at:Source.span -> expected:string option -> string -> unit
(* what a worker found, for the process that writes it *)
val corrected : unit -> (string * (Source.span * string) list) list
val correct : string * (Source.span * string) list -> unit
val write_corrections : unit -> bool
val explain : expected:string option -> got:string -> how:string -> string
val same : expected:string -> got:string -> bool
val literal : indent:int -> string -> string
