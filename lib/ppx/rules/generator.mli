(** A generator for a type, from the type itself. *)

open Ppxlib

exception Unknown of core_type

(** A [Hunt_prop.Gen.t] of this type. A type of the project comes from its own generator, [gen_t] for t and [M.gen] for [M.t],
    or, declared in this file without one, from its definition: every constructor, recursion included. Raises {!Unknown}
    with what has neither. *)
val of_type : at:location -> core_type -> expression
