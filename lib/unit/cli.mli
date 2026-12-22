(** The command line every runner takes, whatever kinds of test it holds. *)

type t = {
  grep : string option;
  only_file : string option;
  list : bool;
  verbose : bool;
  bail : bool;
  manual : bool;
  jobs : int option;
  retries : int;
  timeout : float option;
  headed : bool;
  browsers : int;
  screenshots : string option;
}

val default : t
val usage : string

(** The options in these arguments, or what is wrong with them. *)
val parse : string list -> (t, string) result

(** The arguments of this process. *)
val command_line : unit -> string list

(** This process's options, parsed once. A wrong command line prints {!usage} and exits 2. *)
val get : unit -> t

(** The selection every kind of test shares: by name, by source file. *)

val named : t -> string -> bool
val from_file : t -> string -> bool
