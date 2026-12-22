(** Why a condition is false: what the code [hunt.ppx] makes of a [let%test] notes while it runs.

    Nothing is evaluated twice or in another way than written. A part that comes out false leaves a note of the values it
    was given; when the whole is false, the notes explain it. Only the ppx calls these. *)

(** The source of the condition, and with [given] of the arguments noted, as {!Source.span}s with spaces between them. *)
type spans = string

(** A part whose value is all there is to say. *)
val leaf : spans -> bool -> bool

(** What the ppx knows of a type: a {!Show.shape}, marshalled. *)
type shape = string

(** A comparison, by its own operator; the shapes say how its sides are written. *)
val compare : spans -> ('a -> 'b -> bool) -> 'a -> 'b -> bool

val compare_as : shape -> shape -> spans -> ('a -> 'b -> bool) -> 'a -> 'b -> bool

(** A value of a type the ppx knows, as a text. *)
val print : shape -> 'a -> string

(** A call, and those of its arguments a reader would want to see; the shape is their tuple's. *)
val given : shape -> spans -> ('a -> bool) -> 'a -> bool

val given2 : shape -> spans -> ('a -> 'b -> bool) -> 'a -> 'b -> bool
val given3 : shape -> spans -> ('a -> 'b -> 'c -> bool) -> 'a -> 'b -> 'c -> bool

(** The same after the call, for arguments that are only names and fields: no function for the compiler to make. *)
val called : shape -> spans -> bool -> 'a -> bool

val called2 : shape -> spans -> bool -> 'a -> 'b -> bool
val called3 : shape -> spans -> bool -> 'a -> 'b -> 'c -> bool

(** [let m = mark () in (a || b) && back m]: what was false in one half does not matter if the other holds. *)
type mark

val mark : unit -> mark
val back : mark -> bool

(** The function given to a [for_all]: which element it was. *)
val row : shape -> spans -> ('a -> bool) -> 'a -> bool

(** Run a condition; [Error] says why it is false, from the source in this file. *)
val judge : file:string -> (unit -> bool) -> (unit, string) result
