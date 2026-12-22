(** Differences between two texts, for a failure message a person reads. *)

type 'a edit = Keep of 'a | Drop of 'a | Add of 'a

(** The edits that turn the first list of lines into the second. *)
val lines : string list -> string list -> string edit list

(** Those edits as text: [-] expected, [+] got, [context] unchanged lines around each change. *)
val render : ?context:int -> expected:string -> got:string -> unit -> string

(** A one-line pair as two quoted values with a mark at the first difference; anything longer as a
    line diff. *)
val strings : expected:string -> got:string -> string
