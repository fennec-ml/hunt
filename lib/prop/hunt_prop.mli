(** Properties: something true of every value, tried on a hundred, and when it fails, the smallest value that breaks it.

    {[
      let%prop "reversing twice changes nothing" = fun (l : int list) -> List.rev (List.rev l) = l
    ]}

    The argument types choose the generator: [unit], [int], [bool], [char], [string], [bytes], [float], [int32], [int64];
    [list], [array], [option], [result] and tuples of those; and a type of yours. One that this file defines comes from its
    definition, every constructor and recursion included, unless there is a [gen_t] for it; one of another file from [M.gen].
    Lists and strings are mostly short, some long, a few a thousand elements.

    So a type of calls and a list of them test anything with a state, and a failure shows the shortest list that breaks it:
    {[
      type call = Push of int | Pop
      let%prop "a stack behaves like a list" = fun (calls : call list) ->
        let stack = Stack.create () in
        List.fold_left (step stack) [] calls = List.of_seq (Stack.to_seq stack)
    ]}

    For what a type cannot say, bring the generator:
    {[
      let%prop "clamping" =
        Hunt.Prop.(forall ~print:Print.int Gen.(int_range 0 1000)) (fun n -> let c = clamp ~lo:10 ~hi:90 n in 10 <= c && c <= 90)
    ]}

    The values are the same on every run. [HUNT_SEED=7] tries others, [HUNT_COUNT=10000] more of them: a job for the night.

    A library with properties has [hunt.prop] among its [libraries], or [hunt.ppx] as its {{!page-packages}instrumentation}.

    Built on QCheck, whose generators and printers these are. *)

(** QCheck's generators, but for the sizes of [list], [array], [string] and [bytes]: QCheck's run to 10,000 elements, where nearly all the
    time of such a property goes. These are mostly short, some long, one in twenty up to a thousand. [list_size] and its like
    take any size. *)
module Gen : sig
  include module type of QCheck2.Gen with type 'a t = 'a QCheck2.Gen.t

  val list : 'a t -> 'a list t
  val array : 'a t -> 'a array t
  val string : string t
  val bytes : bytes t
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

(* what let%prop calls *)
val check : name:string -> file:string -> ?print:('a -> string) -> 'a Gen.t -> ('a -> bool) -> unit
val check_named : name:string -> file:string -> QCheck2.Test.t -> unit
