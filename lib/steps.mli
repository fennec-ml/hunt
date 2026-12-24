(** The steps of a browser test. Every one takes the page and returns it, waits for what it needs, and notes itself in the
    page's trace, so a failure can say what was done and which step it was. {!Driver} has the
    steps, {!Browser} shows them. *)

module type PAGE = sig
  type page
  type file = Backend.Action.file = { filename : string; content_type : string; data : string }

  (** {2 Navigation} *)

  (** Go to a path (a leading ['/'] goes to the app) or an absolute URL, and wait for
      the load event.

      [endpoint] names another address of an app that has several, see {!App.command}: [goto ~endpoint:"admin" "/login"].
      [host] keeps the address and changes the name in it, for a server that serves several names:
      [goto ~host:"admin.localhost" "/login"]. *)
  val goto : ?host:string -> ?endpoint:string -> string -> page -> page

  (** What the browser's own buttons do. *)

  val reload : page -> page
  val back : page -> page
  val forward : page -> page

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

      An element is named as a person would name it: ["button=Save"], ["link=Orders"], ["label=Email"], ["text=Sign in"],
      ["dialog=Cart >> button^=Pay"], or by CSS. {!Hunt_unit.Selector} has the whole language.

      Each first waits until its element can be used (it is visible, enabled, at rest, nothing is over it), so nothing is
      needed before it. The mouse and the keyboard are the browser's own, so the page gets the same events as from a
      person. If several elements match, it is the first that can be seen; the report says so.

      [holding] is a key kept down meanwhile: [click ~holding:"Shift" "text=Pears"]. *)

  val click : ?holding:string -> string -> page -> page

  (** [hold sel steps]: the mouse goes down on the element, stays there during these steps, and comes up:
      [page |> hold "button=Hold to send" (expect_visible ".sent")]. *)
  val hold : string -> (page -> 'a) -> page -> page

  val double_click : string -> page -> page
  val right_click : string -> page -> page
  val hover : string -> page -> page

  (** Tick a box or choose a radio button, if it is not already so. *)
  val check : string -> page -> page

  val uncheck : string -> page -> page

  (** [fill selector value] — type [value] into a field; on a [<select>], pick the option whose value — or
      else visible label, as a person picks — is [value]. No such option fails the step, listing them. *)
  val fill : string -> string -> page -> page

  (** Type into the field key by key, after what it holds: for a page that listens to each key. {!fill} is quicker. *)
  val type_text : string -> string -> page -> page

  (** [press selector key] with the element focused: ["Enter"], ["Tab"], ["Escape"], ["Space"], ["Backspace"], ["Delete"],
      ["ArrowUp"] …, ["Home"], ["End"], ["PageUp"], ["PageDown"], ["F1"] … or a character, also held together:
      ["Shift+Tab"], ["Control+k"]; ["Mod"] is Command on a Mac and Control elsewhere. What the browser does with a key
      happens: Enter submits, Space ticks. [press "body"] leaves the focus where it is. *)
  val press : string -> string -> page -> page

  val focus : string -> page -> page
  val blur : string -> page -> page

  (** Actions do this themselves; for a page that loads more as one goes down. *)
  val scroll_to : string -> page -> page

  (** Upload a file in a browser test: [upload selector ~filename ?content_type data] attaches it to the
      [<input type=file>] at [selector], as if the user picked it (then submit its form as usual). Waits
      for the input to be present, not visible: a styled upload button usually hides the real input.
      {[ page |> upload "input[name=cv]" ~filename:"cv.pdf" ~content_type:"application/pdf" pdf_bytes ]} *)
  val upload : string -> filename:string -> ?content_type:string -> string -> page -> page

  (** Several files at once: name, content type, content. *)
  val upload_files : string -> (string * string * string) list -> page -> page

  (** Drag and drop in a browser test: [drag source target] picks up the element at [source] and drops
      it on [target] — the HTML drag-and-drop events a user's drag fires ([dragstart], [dragenter],
      [dragover], [drop], [dragend]) sharing one [DataTransfer], so what the page puts in on pickup is what its drop handler reads. Waits for the source to be actionable and
      the target to be visible. What is not [draggable] is moved with the mouse.
      {[ page |> drag "[data-card=dig]" "[data-column=done]" |> expect_text "[data-column=done]" "Dig" ]} *)
  val drag : string -> string -> page -> page

  (** [type_enter selector value]: {!fill} then {!press} ["Enter"]. *)
  val type_enter : string -> string -> page -> page

  (** Put this into the field as if from the clipboard: a page may take it in its own way, or not at all. *)
  val paste : string -> string -> page -> page

  (** {2 What depends on when} *)

  (** What the page asks the server during these steps gets there only after them, in its order: to see what it shows meanwhile.
      {[
        page |> unanswered (fun page -> page |> click "button=Pay" |> expect_disabled "button=Pay" |> expect_text ".state" "Paying")
        |> expect_text ".state" "Paid"
      ]}
      That is every page, [fetch] and message over a WebSocket; with [only], just requests whose address or body, and messages
      whose text, contain this. *)
  val unanswered : ?only:string -> (page -> page) -> page -> page

  (** [repeat (click "button=Menu") ~until:(expect_visible ".menu")] does it again as long as it comes to nothing: for a page
      whose buttons are there before the script that serves them. *)
  val repeat : (page -> page) -> until:(page -> page) -> page -> page

  (** {2 What a step brings about besides} *)

  (** [page |> accept_dialogs |> click "text=Delete"]: from here on [confirm] is answered with yes, a [prompt] with [typing].
      Unless told, hunt says no to both, and the report shows the question. An [alert] never holds anything up. *)
  val accept_dialogs : ?typing:string -> page -> page

  val dismiss_dialogs : page -> page

  (** The page asked or said this, or does so in time. *)
  val expect_dialog : string -> page -> page

  (** The page that a step opens, a new tab or window:
      [let receipt = page |> opened_by (click "text=Receipt") in receipt |> expect_text "h1" "Receipt"].

      A page and one it opened that talk to each other ([window.opener]) need real windows, and those cost more: say so in
      the test's name, [let%browser "a login in a popup [window]" = fun page -> ...]. *)
  val opened_by : ?name:string -> (page -> page) -> page -> page

  (** The file that a step downloads: [let file = page |> downloaded_by (click "text=Export") in file.data]. *)
  val downloaded_by : (page -> page) -> page -> file

  (** {2 Scoping} *)

  (** [within selector f] runs [f] with every selector inside it prefixed by [selector], then
      returns the original page — so a block of steps can be scoped to a region. *)
  val within : string -> (page -> 'a) -> page -> page

  (** {2 What must become true}

      Each waits, inside the page, until it holds, and fails when the step's time runs out ([--timeout], 5 seconds, as much
      more on a slow machine as that is slower). So a click whose effect takes a moment needs nothing in between, and no test
      sleeps. *)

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

  (** The whole text, but for white space. *)
  val expect_text_is : string -> string -> page -> page

  (** The element is there, without this in its text. *)
  val expect_no_text : string -> string -> page -> page

  (** The whole texts of all that match and can be seen, in this order: [expect_texts "li" [ "Pears"; "Plums" ]]. *)
  val expect_texts : string -> string list -> page -> page

  (** [expect_value selector value]: an input's [value] equals [value]. *)
  val expect_value : string -> string -> page -> page

  (** [expect_checked selector] / [expect_unchecked selector]: the element's [checked] PROPERTY (a
      checkbox/radio's live state — NOT the HTML attribute) is [true] / [false]. *)
  val expect_checked : string -> page -> page

  val expect_unchecked : string -> page -> page

  val expect_enabled : string -> page -> page
  val expect_disabled : string -> page -> page
  val expect_focused : string -> page -> page

  (** Some of it is inside the window. *)
  val expect_in_view : string -> page -> page

  (** Nothing is wider than the window, so nobody has to scroll sideways: [page |> resize 375 812 |> expect_fits]. Inside {!within}
      it is about that element. A failure names what sticks out. *)
  val expect_fits : page -> page

  (** As the browser computes it: [expect_style ".total" "color" "rgb(255, 0, 0)"]. For a class, name it in a selector. *)
  val expect_style : string -> string -> string -> page -> page

  (** [expect_attr selector name value]: the attribute equals [value]. *)
  val expect_attr : string -> string -> string -> page -> page

  (** [expect_count selector n]: [querySelectorAll] length equals [n]. *)
  val expect_count : string -> int -> page -> page

  (** URL ([pathname + search]) contains the substring. *)
  val expect_url : string -> page -> page

  (** The whole of it. *)
  val expect_url_is : string -> page -> page

  (** A JavaScript expression becomes true; one that is a promise is asked again until it promises something true. [descr] labels the step in a trace. *)
  val expect_js : ?descr:string -> string -> page -> page

  (** Alias of {!expect_js}, read as a wait rather than an assertion. *)
  val wait_for : ?descr:string -> string -> page -> page

  (** {2 Reads}

      These end a pipe: they return a value, not the page. One that needs an element waits for it first. *)

  val read_text : string -> page -> string

  (** Now, without waiting: for what is there sometimes, [if is_visible ".cookies" page then ignore (click "text=No" page)]. *)
  val is_visible : string -> page -> bool

  (** Of everything that matches now. *)
  val read_texts : string -> page -> string list

  val read_count : string -> page -> int
  val read_value : string -> page -> string option

  (** [read_attr selector name] *)
  val read_attr : string -> string -> page -> string option

  val read_url : page -> string

  (** The messages it sent over its WebSockets that contain this, oldest first: one click, one order.
      [List.length (read_sent "orders.create" page) = 1] *)
  val read_sent : string -> page -> string list

  (** What the page, or a key like ["Mod+c"], copied last. Each page has a clipboard of its own; yours stays as it is. *)
  val read_clipboard : page -> string

  (** So far the page logged no error or warning, threw nothing, and every script, style sheet and picture loaded. *)
  val expect_no_errors : page -> page

  (** {2 Pictures} *)

  (** [expect_screenshot "home"] compares the page, or the element at [selector], with [screenshots/home.<system>.png] next
      to the test; systems draw text differently, so each has its own. The picture is taken once the page stands still,
      with animations and the text cursor off. [HUNT_UPDATE=1] accepts what it sees; a failure says where the new picture
      and the difference are. [tolerance] is the share of pixels that may differ (default 0; differences too slight to see
      never count). What changes on its own is left out with [hiding]. [full] is the whole page,
      not the window. *)
  val expect_screenshot : ?selector:string -> ?full:bool -> ?hiding:string -> ?tolerance:float -> string -> page -> page

  (** A picture for you to look at, compared with nothing: [picture "cart-phone"] writes [cart-phone.png] into the folder of
      [--screenshots] or [HUNT_SCREENSHOTS]. Without one it does nothing and costs nothing. *)
  val picture : ?selector:string -> ?full:bool -> string -> page -> page

  (** {2 The world around the page} *)

  (** The size of the window (1280 by 800 at first). *)
  val resize : int -> int -> page -> page

  (** Stop the page's clock at this time, for everything opened from here on:
      [page |> at_time "2026-01-02T09:00:00Z" |> goto "/calendar"]. Timers go on. *)
  val at_time : string -> page -> page

  (** Move it on by so many seconds. What the page meant to do in that time, it does now: [advance 3600.] signs out an idle
      user. After {!at_time}, or with an app started [~at_time], whose clock goes on with it. Cookies that end
      after some time grow older too. *)
  val advance : float -> page -> page

  (** What differs from one visitor to the next, for this page from here on:
      [page |> surroundings ~dark:true ~locale:"de-DE" ~timezone:"Europe/Berlin" |> goto "/"]. [mobile] is a touch screen
      and a phone's layout, in the size of {!resize}. [location] is latitude and longitude. [allow] names what the browser
      would ask about: ["notifications"], ["videoCapture"]. [hidden] puts another tab in front of it, as far as the page can tell. *)
  val surroundings :
    ?dark:bool -> ?reduced_motion:bool -> ?print:bool -> ?mobile:bool -> ?offline:bool -> ?hidden:bool -> ?locale:string -> ?timezone:string ->
    ?location:float * float -> ?allow:string list -> page -> page

  (** The same visitor on a device that holds passkeys: it makes one when the page asks for it and signs with it later, without a
      window in which somebody has to touch something. This is a new tab with the same cookies, so go on with the page you get:
      [page |> passkeys |> goto "/settings" |> click "text=Add a passkey"].
      With [~verifies:false] it cannot tell who holds it, by a finger or a PIN: a server that insists on that has to refuse, and
      one that does not has to name the passkeys that will do.
      Browsers have passkeys on [localhost] and over HTTPS only. *)
  val passkeys : ?verifies:bool -> page -> page

  (** Answer the page's requests to an address yourself, from here on; they never leave the browser. [*] stands for anything, a
      path alone is the app's.
      {[
        page
        |> intercept "https://js.stripe.com/*" (fun _ -> Hunt.Stub.hang_up)
        |> intercept "/api/prices" (fun _ -> Hunt.Stub.reply ~status:500 "")
        |> goto "/shop" |> expect_text ".notice" "Prices are not available"
      ]}
      {!Hunt.Stub.pass} lets one go on after all, once the test has seen it. *)
  val intercept : string -> (Stub.request -> Stub.reply) -> page -> page

  (** The value of the app's cookie, also of one that scripts cannot see. *)
  val read_cookie : string -> page -> string option

  val set_cookie : string -> string -> page -> page

  (** Do this once and go on from its result in every other test that asks for the same name: the cookies, the local storage and
      the address the steps ended with. A login takes its time only the first time.
      {[
        let ada = remembered "ada" (fun page -> page |> goto "/login" |> fill "label=Name" "ada" |> click "text=Log in" |> expect_text "h1" "Hello")

        let%browser "her orders" = fun page -> page |> ada |> goto "/orders" |> ignore
      ]}
      A test that signs out signs in by itself, or it does so for all. *)
  val remembered : string -> (page -> page) -> page -> page

  (** {2 Escape hatches}

      Any JavaScript, promises awaited. To assert something, use {!expect_js}. *)

  (** Run this in every document opened from here on, before its own scripts: something stored, or a browser without a feature.
      [page |> before_load "delete window.PublicKeyCredential" |> goto "/login"] *)
  val before_load : string -> page -> page

  (** run JS for its side effect, keep piping *)
  val eval : string -> page -> page

  (** run JS and return its value as a string *)
  val eval_get : string -> page -> string
end
