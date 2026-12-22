(** Enough HTML to post a page's form the way a browser would. *)

type form = {
  action : string option;
  meth : string;  (** upper case *)
  fields : string list;  (** the names of its controls *)
  hidden : (string * string) list;
}

val forms : string -> form list

(** Every hidden input of the page, in a form or not. *)
val hidden : string -> (string * string) list

val unescape : string -> string
