(** The types a file declares, for the tests in it: how their values are written, and how to generate them. A ppx sees no other
    file's. *)

open Ppxlib

(** Note the declarations of this file; before its tests are expanded. *)
val remember : structure -> unit

(** Something the file defines, the modules around it, and where it needs no path. *)
type 'a entry = { it : 'a; modules : string list; inside : location }

type declared = type_declaration entry

(** The type a name means at a place. *)
val find : at:location -> Longident.t -> declared option

(** Whether a value of this name is defined there, and as what. *)
val defines : at:location -> Longident.t -> bool

val definition : at:location -> Longident.t -> expression option

(** A name of the module a type is in, as written where the type is used. *)
val beside : from:location -> declared -> string -> Longident.t

(** How a value of this type is written. *)
val shape : at:location -> core_type -> Hunt_unit.Show.shape

(** The type of a constructor, or of a field; [Any] if this file does not declare it. *)
val shape_of_constructor : at:location -> Longident.t -> Hunt_unit.Show.shape

val shape_of_record : at:location -> Longident.t -> Hunt_unit.Show.shape
val shape_of_field : at:location -> Longident.t -> Hunt_unit.Show.shape

(** As an argument of {!Hunt_unit.Ppx}: one constant, whatever the size of the type, read only on a failure. *)
val constant : loc:location -> Hunt_unit.Show.shape -> expression
