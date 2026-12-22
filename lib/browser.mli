(** Write browser tests: a real Chrome, driven the way a person uses it.

    {[
      open Hunt.Browser

      let%browser "apply with a CV" = fun page ->
        page
        |> goto "/jobs/night-watch"
        |> click "text=Apply"
        |> fill "label=Your name" "Rumi"
        |> upload "input[name=cv]" ~filename:"cv.pdf" ~content_type:"application/pdf" pdf
        |> click "form button[type=submit]"
        |> expect_text ".notice" "Your application is in"
        |> ignore
    ]}

    No driver to install: hunt finds the Chrome or Chromium on the machine ([CHROME] names another) and speaks to it itself.
    Each test has a page with cookies and storage of its own. A failed step reports every step before it, what the element
    looked like, what the page logged, and what usually causes this.

    An element is named by a CSS selector, or as a person would: [text=Sign in] is the innermost element with exactly that
    text, [label=Email] the field with that label or placeholder. Both work after a CSS scope: [".cart text=Remove"].
    [li:has-text("Pears") button] is the button in the item that says so, [li nth=0] the first item and [nth=-1] the last,
    [".cart >> text=Remove"] the second inside the first. Open shadow roots are searched like the rest of the page; into a
    frame of the same site it goes with [">>"]: ["iframe >> text=Pay"]. {!Http} reads the same language. *)

include Steps.PAGE
include module type of Hunt_unit.Text

(** Register a test without the ppx, against an app of its own if given. *)
val test : ?app:App.t -> string -> (page -> unit) -> unit

(**/**)

module Ppx : sig
  val test : Hunt_unit.case -> (page -> unit) -> unit
end
