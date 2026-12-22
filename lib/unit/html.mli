(** Enough HTML to post a page's form the way a browser would, and to look at what a page says. *)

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
val is_space : char -> bool

(** {1 The page as a tree} *)

type element = { tag : string; attrs : (string * string) list; parent : element option; mutable children : node list }
and node = Element of element | Words of string

(** The document, whose children are what the page has at the top. Never fails: what a page leaves open or closes twice is
    put right much as a browser does. *)
val parse : string -> element

(** All below it, in the order of the page. *)
val inside : element -> element list

(** The children of its parent. *)
val siblings : element -> element list

val is_inside : element -> element -> bool

(** Its text, runs of space as one. *)
val text : element -> string

(** A label's own words. *)
val label : element -> string

(** Its contents as a screen reader says them: pictures by their [alt], nothing that is hidden. *)
val spoken : element -> string

val squash : string -> string

(** For a reader: the tag, and its text. *)
val show : element -> string
