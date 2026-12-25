(* What let%prop expands to. Where [hunt.prop] is missing in the [(libraries ...)], the compiler says that this module is unbound: its name
   is the message. *)

val check : name:string -> file:string -> ?print:('a -> string) -> 'a Hunt_prop.Gen.t -> ('a -> bool) -> unit
val check_named : name:string -> file:string -> QCheck2.Test.t -> unit
