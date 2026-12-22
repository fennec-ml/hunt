(** Libraries whose tests nobody runs. *)

(** The workspace's library folders with hunt tests, but with neither [(inline_tests)] nor one of these source files. *)
val find : files:string list -> string list
