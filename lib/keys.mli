(** Names of keys, as the browser's input wants them. *)

type t = {
  key : string;
  code : string;
  number : int;  (** the virtual key code *)
  text : string;  (** what it types, [""] for nothing *)
  modifiers : int;  (** the bits of what is held with it *)
  commands : string list;  (** what an editor does with it on a Mac, where the system and not the browser knows *)
}

(** ["Enter"], ["a"], ["Shift+Tab"], ["Mod+k"]. Fails with the names there are. *)
val parse : string -> t

(** The bit of a key that is held: ["Shift"], ["Control"], ["Alt"], ["Meta"], ["Mod"]. *)
val modifier : string -> int option
