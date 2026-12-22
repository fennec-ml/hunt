(** Show any value in a failure message without a printer.

    OCaml keeps no types at run time, so this reads the value's shape: strings, floats, numbers, lists,
    arrays, tuples and records (field order, no names) read as written; a constant constructor is its
    number and one with arguments is [#tag(…)]. Good enough to see {e what differs}; pass a real printer
    where the exact form matters. Bounded in size and depth, so a cyclic value is safe. *)

val value : 'a -> string

(** What the source gives away of a type: [Some 3], [Error `Gone] and [Active] are read as written, not by shape. Where the
    value has another form after all, it is shown as {!value} shows it. *)
type shape =
  | Any
  | Bool
  | Char
  | Unit
  | Option of shape
  | Result of shape * shape
  | List of shape
  | Tuple of shape list
  | Constructor of string * shape list
  | Variants of (string * shape option) list
  | Sum of (string * shape list) list
  | Record of (string * shape) list
  | Same of shape ref

val shaped : shape -> 'a -> string
val is_function : 'a -> bool

(** Whether the value is a string, which gets a text diff instead. *)
val is_string : 'a -> bool
