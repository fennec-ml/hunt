(** A test's own source text: quoted in its failure, and corrected by a promoted golden. *)

(** ["line:col-line:col"]: lines from 1, columns in bytes from 0, the end exclusive. *)
type span = string

val line : span -> int

(** What is written there, on one line; [None] when the file is not at hand. *)
val text : file:string -> span -> string option

(** The text with each span replaced. *)
val replace : string -> (span * string) list -> string

(** The first line of a copy that dune's [copy_files#] made, which names the source, and the source itself. *)
val without_directive : string -> string * string
