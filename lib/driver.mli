(** The steps of a browser test, over any {!Backend.S}: the real browser, or a fake one in hunt's own tests.

    Every step takes the page and returns it, waits for what it needs, and notes itself in the page's trace, so a failure
    can say what was done and which step it was. *)

module type PAGE = sig
  type page

  (** {2 Navigation} *)

  (** Go to a path (a leading ['/'] goes to the app) or an absolute URL, and wait for
      the load event.

      [endpoint] names another address of an app that has several, see {!App.command}: [goto ~endpoint:"admin" "/login"].
      [host] keeps the address and changes the name in it, for a server that serves several names:
      [goto ~host:"admin.localhost" "/login"]. *)
  val goto : ?host:string -> ?endpoint:string -> string -> page -> page

  (** A second page that shares nothing with the first, cookies included: another user. Its steps appear in the same
      report, under its name.
      {[
        let%browser "a message from one appears for the other" = fun ada ->
          let bob = another ~name:"bob" ada in
          ada |> goto "/room" |> ignore;
          bob |> goto "/room" |> ignore;
          ada |> type_enter ".composer input" "hello" |> ignore;
          bob |> expect_text ".feed" "hello" |> ignore
      ]} *)
  val another : ?name:string -> page -> page

  (** {2 Actions}

      Each first waits until its element can be used, so nothing is needed before it. *)

  val click : string -> page -> page

  (** [fill selector value] — type [value] into a field; on a [<select>], pick the option whose value — or
      else visible label, as a person picks — is [value]. No such option fails the step, listing them. *)
  val fill : string -> string -> page -> page

  (** [press selector key] — focus the element and press [key] as a person would, through the
      browser's real input pipeline: ["Enter"], ["Tab"], ["Escape"], ["Space"] / [" "], ["Backspace"],
      ["Delete"], the arrows (["ArrowUp"] …), ["Home"] / ["End"] / ["PageUp"] / ["PageDown"], or one
      character. The browser's default actions follow — Enter activates a focused button and submits
      its form, Space toggles a checkbox, a character is typed — exactly as for a keyboard user. *)
  val press : string -> string -> page -> page

  (** Upload a file in a browser test: [upload selector ~filename ?content_type data] attaches it to the
      [<input type=file>] at [selector], as if the user picked it (then submit its form as usual). Waits
      for the input to be present, not visible: a styled upload button usually hides the real input.
      {[ page |> upload "input[name=cv]" ~filename:"cv.pdf" ~content_type:"application/pdf" pdf_bytes ]} *)
  val upload : string -> filename:string -> ?content_type:string -> string -> page -> page

  (** Drag and drop in a browser test: [drag source target] picks up the element at [source] and drops
      it on [target] — the HTML drag-and-drop events a user's drag fires ([dragstart], [dragenter],
      [dragover], [drop], [dragend]) sharing one [DataTransfer], so what the page puts in on pickup is what its drop handler reads. Waits for the source to be actionable and
      the target to be visible.
      {[ page |> drag "[data-card=dig]" "[data-column=done]" |> expect_text "[data-column=done]" "Dig" ]} *)
  val drag : string -> string -> page -> page

  (** [type_enter selector value]: {!fill} then {!press} ["Enter"]. *)
  val type_enter : string -> string -> page -> page

  (** {2 Scoping} *)

  (** [within selector f] runs [f] with every selector inside it prefixed by [selector], then
      returns the original page — so a block of steps can be scoped to a region. *)
  val within : string -> (page -> 'a) -> page -> page

  (** {2 What must become true}

      Each waits, inside the page, until it holds, and fails when the step's time runs out ([--timeout], 5 seconds). So
      a click whose effect takes a moment needs nothing in between, and no test sleeps. *)

  (** The steps after it have this many seconds each: [page |> wait_up_to 20. |> expect_visible ".report"]. *)
  val wait_up_to : float -> page -> page

  val wait_visible : string -> page -> page
  val wait_hidden : string -> page -> page
  val expect_visible : string -> page -> page
  val expect_hidden : string -> page -> page

  (** matches \>= 1 element *)
  val expect_present : string -> page -> page

  (** matches 0 elements *)
  val expect_detached : string -> page -> page

  (** [expect_text selector substring]: the element's text contains [substring]. *)
  val expect_text : string -> string -> page -> page

  (** [expect_value selector value]: an input's [value] equals [value]. *)
  val expect_value : string -> string -> page -> page

  (** [expect_checked selector] / [expect_unchecked selector]: the element's [checked] PROPERTY (a
      checkbox/radio's live state — NOT the HTML attribute) is [true] / [false]. *)
  val expect_checked : string -> page -> page

  val expect_unchecked : string -> page -> page

  (** [expect_attr selector name value]: the attribute equals [value]. *)
  val expect_attr : string -> string -> string -> page -> page

  (** [expect_count selector n]: [querySelectorAll] length equals [n]. *)
  val expect_count : string -> int -> page -> page

  (** URL ([pathname + search]) contains the substring. *)
  val expect_url : string -> page -> page

  (** A synchronous boolean JS expression becomes true. [descr] labels the step in a trace. *)
  val expect_js : ?descr:string -> string -> page -> page

  (** Alias of {!expect_js}, read as a wait rather than an assertion. *)
  val wait_for : ?descr:string -> string -> page -> page

  (** {2 Reads}

      These end a pipe: they return a value, not the page. One that needs an element waits for it first. *)

  val read_text : string -> page -> string
  val read_count : string -> page -> int
  val read_value : string -> page -> string option

  (** [read_attr selector name] *)
  val read_attr : string -> string -> page -> string option

  val read_url : page -> string

  (** The page logged no error or warning and threw nothing so far. *)
  val expect_no_errors : page -> page

  (** {2 Pictures} *)

  (** [expect_screenshot "home"] compares the page, or the element at [selector], with [screenshots/home.<system>.png] next
      to the test; systems draw text differently, so each has its own. The picture is taken once the page stands still,
      with animations and the text cursor off. [HUNT_UPDATE=1] accepts what it sees; a failure says where the new picture
      and the difference are. [tolerance] is the share of pixels that may differ (default 0; differences too slight to see
      never count). *)
  val expect_screenshot : ?selector:string -> ?tolerance:float -> string -> page -> page

  (** The size of the window (1280 by 800 at first). *)
  val resize : int -> int -> page -> page

  (** Stop the page's clock at this time, for everything opened from here on:
      [page |> at_time "2026-01-02T09:00:00Z" |> goto "/calendar"]. *)
  val at_time : string -> page -> page

  (** {2 Escape hatches}

      Any JavaScript, promises awaited. To assert something, use {!expect_js}. *)

  (** run JS for its side effect, keep piping *)
  val eval : string -> page -> page

  (** run JS and return its value as a string *)
  val eval_get : string -> page -> string
end

module Make (B : Backend.S) : sig
  include PAGE

    (** What the steps drive. *)
    val page :
      backend:B.t -> now:(unit -> float) -> ?base_url:string -> ?endpoints:(string * string) list -> timeout:float -> unit -> page

    val backend : page -> B.t

    (** The steps so far, in order. *)
    val trace : page -> Failure.step list

    (** A step's condition did not hold; its trace has the reason. *)
    exception Step_failed
end
