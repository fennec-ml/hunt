(** The command line every runner takes, whatever kinds of test it holds. *)

type t = {
  grep : string option;
  only_files : string list;  (** none: from every one *)
  list : bool;
  verbose : bool;
  bail : bool;
  manual : bool;
  jobs : int option;
  retries : int;
  timeout : float option;
  headed : bool;
  screenshots : string option;
}

val default : t
val usage : string

(** The options in these arguments, or what is wrong with them. *)
val parse : string list -> (t, string) result

(** What to read instead of this process's arguments: for a program that loads test runners into itself and has a command line
    of its own. Set it before the first of them runs. *)
val instead : string list option ref

(** The arguments of this process, or {!instead}. *)
val command_line : unit -> string list

(** This process's options, parsed once. A wrong command line prints {!usage} and exits 2. *)
val get : unit -> t

(** The selection every kind of test shares: by name, by source file. *)

(** Somebody asked this very runner for some of its tests. *)
val filtered_by_hand : t -> bool

val named : t -> string -> bool
val from_file : t -> string -> bool
