(** Which element a test means, in one language for a page in a browser and for the HTML of a response.

    CSS, and the ways a person names things:
    - [text=Sign in]: the element with exactly this text, alone or in a part of the page: [.cart text=Remove]. After the
      selector of the element itself it picks that one: [button text=Save];
    - [label=Email]: the control with this label, [aria-label] or placeholder;
    - [li:has-text("Ada")]: an element with this text somewhere in it, to go on from: [li:has-text("Ada") button];
    - [nth=2] at the end: the third of several; [nth=-1] is the last;
    - [a >> b]: b, looked for inside a. [within] does this.

    The browser's own part of it is in [page.js]; this one reads HTML. *)

(** All that match, in the order of the page. Raises [Failure] for what is no selector, or needs a browser ([:hover]). *)
val all : Html.element -> string -> Html.element list
