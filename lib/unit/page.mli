(** What a piece of HTML says, by selector: for a function that renders a page, a part of one, or a mail.
    {[
      let%test "an empty cart says so" = Page.text "h2" (Cart.render []) = "Nothing in here yet"
      let%test "a line for each thing" = Page.texts "li" (Cart.render [ pears; plums ]) = [ "Pears"; "Plums" ]
      let%test "nothing to pay, no button" = not (Page.has "button=Pay" (Cart.render []))
    ]}
    The selectors are those of the HTTP and the browser tests, see {!Selector}. *)

(** The text of the first that matches, runs of space as one. Fails if nothing does, saying what is there. *)
val text : string -> string -> string

(** Of all that match, maybe none. *)
val texts : string -> string -> string list

(** [attr "link=Orders" "href" html], if it has one. Fails if nothing matches. *)
val attr : string -> string -> string -> string option

(** Of all that match and have it: [attrs "a" "href" html]. *)
val attrs : string -> string -> string -> string list

val count : string -> string -> int
val has : string -> string -> bool
