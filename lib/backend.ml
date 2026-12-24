(** What the steps of a browser test ask of a page: the real one in a Chrome ({!Cdp_backend}), or a fake in hunt's own tests.
    Types only, so this file is its own interface.

    What a step waits for is data, a {!Cond.t}. The page waits for it on its own, in one round trip; if the time runs out, it
    says why, as a {!Diag.t}. *)

module Cond = struct
  type t =
    | Visible of string
    | Hidden of string  (** nothing that matches can be seen, or nothing matches *)
    | Present of string
    | Detached of string
    | Text of string * string  (** contains *)
    | Text_is of string * string  (** but for white space *)
    | Text_not of string * string  (** does not contain *)
    | Texts of string * string list  (** of all that can be seen, in order *)
    | Value of string * string
    | Checked of string * bool
    | Enabled of string * bool
    | Focused of string
    | In_view of string
    | Style of string * string * string  (** the property as the browser computed it *)
    | Attr of string * string * string
    | Count of string * int
    | Url of string  (** path and query contain *)
    | Url_is of string
    | Actionable of string  (** visible, enabled, at rest, and nothing over it *)
    | Fits of string  (** nothing sticks out sideways: of the element, or for [""] of the window *)
    | Js of string  (** an expression is true, or promises to be *)
    | No_errors

  let selector = function
    | Visible s | Hidden s | Present s | Detached s | Text (s, _) | Text_is (s, _) | Text_not (s, _) | Texts (s, _) | Value (s, _) | Checked (s, _)
    | Enabled (s, _) | Focused s | In_view s | Style (s, _, _) | Attr (s, _, _) | Count (s, _) | Actionable s -> Some s
    | Url _ | Url_is _ | Js _ | No_errors -> None
    | Fits s -> if s = "" then None else Some s
end

(** Why it did not come about. Next to the reason, what the page looked like at that moment. *)
module Diag = struct
  type reason =
    | No_match of string  (** what comes nearest, or [""] *)
    | In_frame of string  (** what would match, inside a frame *)
    | Bad_selector of string
    | Hidden_display of string
    | Hidden_visibility of string
    | Hidden_opacity
    | Zero_size
    | Disabled
    | Still_enabled
    | Moving
    | Covered of string  (** by this element *)
    | Not_hit_testable
    | Out_of_view
    | Still_visible
    | Still_present of int
    | Wrong_count of int
    | Text_mismatch of string
    | Texts_mismatch of string list
    | Value_mismatch of string option  (** None: it has no value *)
    | Checked_mismatch of bool
    | Not_focused of string  (** this one has it, or [""] *)
    | Style_mismatch of string
    | Attr_absent
    | Attr_mismatch of string
    | No_option of string * string list  (** the one asked for, and those there are *)
    | Refused of string  (** the element does not take this *)
    | Url_mismatch of string
    | Too_wide of string  (** by how much, and what sticks out *)
    | Js_false
    | Js_threw of string
    | Nav_error of string
    | Nav_timeout
    | Nothing_came of string  (** the dialog, page or file that was to *)
    | Backend_error of string
    | Logged  (** see [logs] *)
    | Picture of string
    | Unknown of string

  type t = {
    reason : reason;
    selector : string option;
    matched : int;  (** elements, -1 if it is not about any *)
    other : int option;  (** the element has not the text, but this one of the others that match has *)
    outer_html : string option;
    probe : (string * bool) list;  (** the selector part by part, and whether so much of it matches *)
    url : string;
    ready : string;  (** [document.readyState], and the status if the server answered with an error *)
    logs : string list;
  }

  let make ?(selector = None) ?(matched = -1) ?(other = None) ?(outer_html = None) ?(probe = []) ?(url = "") ?(ready = "") ?(logs = []) reason =
    { reason; selector; matched; other; outer_html; probe; url; ready; logs }
end

module Action = struct
  type file = { filename : string; content_type : string; data : string }

  type t =
    | Click of { right : bool; times : int; holding : string option }
    | Hold  (** the mouse goes down on it, until [release] *)
    | Hover
    | Fill of string
    | Type of string  (** key by key *)
    | Press of string
    | Check of bool
    | Focus
    | Blur
    | Scroll
    | Upload of file list
    | Paste of string
    | Drag of string  (** onto this one *)

  (** What it waits for. A file field is often hidden, and a key goes to whatever is there. *)
  let needs selector : t -> Cond.t = function
    | Click _ | Hold | Hover | Paste _ | Fill _ | Type _ | Check _ | Drag _ -> Actionable selector
    | Press _ | Focus | Blur | Scroll | Upload _ -> Present selector
end

(** What the page finds itself in; [None] is as it was. *)
module Surroundings = struct
  type t = {
    dark : bool option;
    reduced_motion : bool option;
    print : bool option;
    mobile : bool option;
    offline : bool option;
    hidden : bool option;
    locale : string option;
    timezone : string option;
    location : (float * float) option;
    allow : string list;
  }
end

(** An app's time of day: how many nanoseconds from the real one, and to let it go on by so many seconds. *)
type app_clock = { ahead : unit -> int; advance : float -> unit }

module type S = sig
  type t
  type 'a outcome := ('a, Diag.t) result

  val navigate : t -> url:string -> timeout:float -> unit outcome
  val move : t -> [ `Back | `Forward | `Reload ] -> timeout:float -> unit outcome
  val wait : t -> Cond.t -> timeout:float -> unit outcome

  (** Waits for what the action {!Action.needs}, too. *)
  val act : t -> selector:string -> Action.t -> timeout:float -> unit outcome

  (** The mouse, that a [Hold] left down, comes up. *)
  val release : t -> unit

  (** What happened since the last call that the test did not do itself. *)
  val notes : t -> string list

  (** {2 Reads, without a wait} *)

  val read_text : t -> selector:string -> string option
  val read_texts : t -> selector:string -> string list
  val read_value : t -> selector:string -> string option
  val read_attr : t -> selector:string -> name:string -> string option
  val read_count : t -> selector:string -> int
  val current_url : t -> string

  (** Promises awaited, the value as text. *)
  val eval : t -> string -> string

  (** {2 What a step brings about besides} *)

  (** From now on: say yes or no, and to a prompt this. *)
  val answer_dialogs : t -> yes:bool -> text:string -> unit

  (** One with this text has appeared, or does. *)
  val dialog : t -> string -> timeout:float -> unit outcome

  (** Called before the step; the result waits for the first page, or file, that came of it. [prepare] sees the page before it
      loads, where that is possible. *)
  val opening : t -> prepare:(t -> unit) -> timeout:float -> t outcome

  val downloading : t -> timeout:float -> Action.file outcome

  (** {2 The world around the page} *)

  (** A page of its own in a context of its own, for as long as this one. *)
  val sibling : t -> t

  val resize : t -> width:int -> height:int -> unit
  val surround : t -> Surroundings.t -> unit

  (** The page to go on with, as the same visitor: its device holds passkeys. *)
  val with_passkeys : t -> verifies:bool -> t

  (** Stop the clock of the documents opened from now on. *)
  val at_time : t -> string -> unit outcome

  (** The clock of the documents opened from now on goes on so many nanoseconds from the real one. *)
  val move_clock : t -> int -> unit

  val advance : t -> float -> unit outcome

  (** Requests to these addresses do not leave the browser. *)
  val intercept : t -> string -> (Stub.request -> Stub.reply) -> unit

  (** From now on what the page asks (all, or what contains this) waits; [answer_again] sends it off, in its order. *)
  val hold_back : t -> string option -> unit

  val answer_again : t -> unit

  (** Runs in every document opened from now on, before its own scripts. *)
  val before_load : t -> string -> unit

  (** What it sent over its sockets, and what it copied last. *)
  val sent : t -> string list

  val clipboard : t -> string
  val cookie : t -> string -> string option
  val set_cookie : t -> url:string -> string -> string -> unit

  (** Everything that says who this is, and going on as them where they left off. *)
  type session

  val session : t -> session
  val resume : t -> session -> timeout:float -> unit outcome

  (** {2 Pictures} *)

  (** Whatever is there, if anything. *)
  val screenshot : t -> string option

  (** The page or an element, once it stands still. *)
  val picture : t -> selector:string option -> full:bool -> hiding:string option -> timeout:float -> (string, string) result

  (** The share of pixels that differ, and a picture of where. *)
  val picture_difference : t -> string -> string -> (float * string, string) result
end
