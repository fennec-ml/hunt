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

    Requests go to the same app, and are the quickest way to what a test needs before it starts, or to see what came of it:
    [Hunt.Http.post "/api/orders" ~json:order; page |> goto "/orders" |> ...]. They have cookies of their own.

    An element is named by a CSS selector, or as a person would: [text=Sign in] is the innermost element with exactly that
    text, [label=Email] the field with that label or placeholder. Both work after a CSS scope: [".cart text=Remove"].
    [li:has-text("Pears") button] is the button in the item that says so, [li nth=0] the first item and [nth=-1] the last,
    [".cart >> text=Remove"] the second inside the first. Open shadow roots are searched like the rest of the page; into a
    frame of the same site it goes with [">>"]: ["iframe >> text=Pay"]. {!Http} reads the same language. *)

include Steps.PAGE
include module type of Hunt_unit.Text

(** What every page starts with, those of {!another} and {!opened_by} too:
    {[
      (* test/app.ml *)
      let () = Hunt.Browser.(always (fun page -> page |> intercept "https://tiles.example/*" (fun _ -> tile) |> wait_up_to 10.))
    ]}
    Pages have no internet: what is not on this machine does not answer, so no test depends on it, and none leaves a trace
    there. Answer what the pages need with {!intercept}, or set [HUNT_INTERNET=1]. An app that is elsewhere ({!App.at},
    [HUNT_URL]) has it. A name that ends in [.test] is this machine: [goto ~host:"shop.test" "/"]. *)
val always : (page -> page) -> unit

(** On a machine without Chrome, browser tests are skipped and the run says so; without this they fail. For a package whose
    tests run on machines that are not yours, as opam's do:
    {[
      let () = Hunt.Browser.optional ()
    ]} *)
val optional : unit -> unit

(** Register a test without the ppx, against an app of its own if given. *)
val test : ?app:App.t -> string -> (page -> unit) -> unit

(**/**)

module Ppx : sig
  val test : Hunt_unit.case -> (page -> unit) -> unit
end
