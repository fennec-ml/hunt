(** Properties: something true of every value, tried on a hundred, and when it fails, the smallest value that breaks it.

    {[
      let%prop "reversing twice changes nothing" = fun (l : int list) -> List.rev (List.rev l) = l
    ]}

    The argument types choose generator and printer: [unit], [int], [bool], [char], [string], [float], [int32], [int64];
    [list], [array], [option], [result] and tuples of those; and a type of yours, [M.t] through [M.gen] or [t] through [gen_t].
    Up to four arguments. Lists and strings are mostly short, some long, a few a thousand elements.

    For what a type cannot say, bring the generator:
    {[
      let%prop "clamping" =
        Hunt.Prop.(forall ~print:Print.int Gen.(int_range 0 1000)) (fun n -> let c = clamp ~lo:10 ~hi:90 n in 10 <= c && c <= 90)
    ]}

    The values are the same on every run. [HUNT_SEED=7] tries others, [HUNT_COUNT=10000] more of them: a job for the night.

    Built on QCheck, whose generators and printers these are. *)

(** QCheck's generators, but for the sizes of [list], [array] and [string]: QCheck's run to 10,000 elements, where nearly all the
    time of such a property goes. These are mostly short, some long, one in twenty up to a thousand. [list_size] and its like
    take any size. *)
module Gen : sig
  include module type of QCheck2.Gen with type 'a t = 'a QCheck2.Gen.t

  val list : 'a t -> 'a list t
  val array : 'a t -> 'a array t
  val string : string t
end

module Print = QCheck2.Print

(** [forall gen holds] is the property, for a [let%prop] that brings its own generator. [count] values (default 100); without
    [print] a failure cannot show the value. *)
val forall : ?count:int -> ?print:('a -> string) -> 'a Gen.t -> ('a -> bool) -> QCheck2.Test.t

(** [agree gen reference candidate]: both give the same for every value. For a fast version against the obvious one, or a
    rewrite against what it replaces. [show] prints a result. *)
val agree : ?count:int -> ?print:('a -> string) -> ?show:('b -> string) -> 'a Gen.t -> ('a -> 'b) -> ('a -> 'b) -> QCheck2.Test.t

(** Inside a property: skip values for which this is false. *)
val assume : bool -> unit

(**/**)

(* what let%prop expands to *)
val check : name:string -> ?print:('a -> string) -> 'a Gen.t -> ('a -> bool) -> unit
val check_named : name:string -> QCheck2.Test.t -> unit
val uncurry2 : ('a -> 'b -> 'c) -> 'a * 'b -> 'c
val uncurry3 : ('a -> 'b -> 'c -> 'd) -> 'a * 'b * 'c -> 'd
val uncurry4 : ('a -> 'b -> 'c -> 'd -> 'e) -> 'a * 'b * 'c * 'd -> 'e
