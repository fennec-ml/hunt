(** What a mail says, as the person who gets it sees it. *)

type attachment = { filename : string; content_type : string; data : string }
type t = { text : string; html : string; attachments : attachment list }

(** The parts of a body, decoded, all text in UTF-8. *)
val read : headers:(string * string) list -> string -> t

(** A header with its encoded words decoded: ["=?utf-8?B?R3LDvMOfZQ==?="] is ["Grüße"]. *)
val words : string -> string

(** For whoever reads headers: the name and value of a line, and lines whose continuations are joined. *)

val header : string -> (string * string) option

val unfold : string list -> string list
