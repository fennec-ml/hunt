(** What must be gone when the runner is, whatever way it ends: programs with all they started, and temporary files. At its
    end, on Control-C, and even when it is killed (as dune does in watch mode, when the next change comes): then by a shell that
    has nothing else to do than to notice. *)

(** A program started in a session of its own, by its pid; and that it has ended. *)
val started : int -> unit

val ended : int -> unit

(** Kill it and all it started: whether nobody is left. If not, ask again: one may just have been started, or is not dead yet. *)
val end_group : int -> bool

(** An empty file or folder of ours, somewhere temporary. *)
val file : string -> suffix:string -> string

val folder : ?within:string -> string -> string

(** Remove a file or a whole folder, one of ours or not; it may be gone already. *)
val remove : string -> unit

(** Remove one of ours that a test is done with. If something is still writing there, it goes at the end of the run: what the test
    found out does not depend on it. *)
val discard : string -> unit

(** It stays, for someone to look at. *)
val keep : string -> unit
