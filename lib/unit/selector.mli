(** Which element a test means, in one language for a page in a browser, the HTML of a response, and HTML a function renders.

    CSS, and the ways a person names things:
    - [text=Sign in]: the element with exactly this text, alone or in a part of the page: [.cart text=Remove]. After the
      selector of the element itself it picks that one: [button text=Save];
    - [button=Save], [link=Orders], [heading=Welcome], [dialog=Cart], [row=...], [tab=...], [checkbox=...]: what it is and what
      it is called, any ARIA role. The name is what a screen reader says: [aria-label], the label, the picture's [alt], the
      contents. A dialog, a section or a table without a name goes by its heading. [role=alert] asks for no name;
    - [label=Email]: the control with this label, [aria-label] or placeholder;
    - [text^=Total], [button^=Remove], [label*=mail]: that starts with this, or contains it;
    - [li:has-text("Ada")]: an element with this text somewhere in it, to go on from: [li:has-text("Ada") button];
    - [nth=2] at the end: the third of several; [nth=-1] is the last;
    - [a >> b]: b, looked for inside a: [dialog=Cart >> button=Pay]. [within] does this.

    The browser's own part of it is in [page.js]; this one reads HTML. *)

(** All that match, in the order of the page. Raises [Failure] for what is no selector, or needs a browser ([:hover]). *)
val all : Html.element -> string -> Html.element list

(** For a reader, when nothing matches: what comes nearest. *)
val nearest : Html.element -> string -> string

(** The roles, each with the elements that have it without saying so, as CSS. *)
val roles : (string * string) list

(** The roles that go by a heading, not by all they contain. *)
val holds_others : string list
