(** Show any value in a failure message without a printer.

    OCaml keeps no types at run time, so this reads the value's shape: strings, floats, numbers, lists,
    arrays, tuples and records (field order, no names) read as written; a constant constructor is its
    number and one with arguments is [#tag(…)]. Good enough to see {e what differs}; pass a real printer
    where the exact form matters. Bounded in size and depth, so a cyclic value is safe. *)

val value : 'a -> string

(** Whether the value is a string, which gets a text diff instead. *)
val is_string : 'a -> bool
