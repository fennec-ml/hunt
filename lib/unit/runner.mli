(** Runs inline tests and says what came of them.

    A test has a time budget and is judged by its own time ({!Budget_clock}); one over it gets a second run, alone, and only its
    time counts then. Most runs are over before a second process has started; one that is not is shared among processes, file by
    file ({!Workers}), as far as there is room ({!Slots}). *)

(** Passed, failed, goldens that changed, why the skipped ones were, and each test's milliseconds. [libraries]: each in its own library's folder. *)
val run : libraries:bool -> Cli.t -> Registry.entry array -> int * int * int * string list * (float * string) list

(** True if this process is a worker of another, and has done its part. *)
val work : libraries:bool -> Registry.entry array -> bool

(** [unnamed]: how many the command line left out. *)
val summary : passed:int -> failed:int -> changed:int -> skipped:string list -> unnamed:int -> (float * string) list -> string

(** Where a test is: [file:line]. *)
val at : Registry.case -> string
