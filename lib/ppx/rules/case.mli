(** One [let%… "name" = …]: its parts, and the constant that describes it at run time. *)

open Ppxlib

type t = { name : string; binding : value_binding; loc : location }

(** Read the payload of [let%<what>]; [form] completes the message when it has another shape. *)
val of_payload : loc:location -> what:string -> form:string -> payload -> t

(** The [Hunt_unit.case] of this test. A malformed budget in its name is a compile error. *)
val record : t -> expression

(** A location as a [Hunt_unit.Source.span]. *)
val span : location -> expression

val span_text : location -> string
