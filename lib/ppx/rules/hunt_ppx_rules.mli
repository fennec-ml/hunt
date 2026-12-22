(** hunt's rewriting rules as a library, so another ppx can carry them.

    A project that runs a ppx of its own over every file can register hunt's rules in it: one preprocessing
    step per file then, not two. The same goes for a check over the project's source, a rule the compiler
    cannot state. This is the whole ppx of a project that keeps file access in one library:
    {[
      (* tools/ppx/my_ppx.ml, a (kind ppx_rewriter) library over hunt.ppx.rules *)
      let () = Hunt_ppx_rules.register ~check:Boundary.check "my_project"
    ]}
    with, in its stanza, [(kind (ppx_rewriter (cookies (inline_tests %{inline_tests}))))] and
    [(ppx_runtime_libraries hunt.unit)]. Its users write [(inline_tests (backend hunt.runner))]. *)

(** Register everything under this name. [check] sees each file as written, tests included, before anything is
    expanded or dropped; it rejects with [Location.raise_errorf]. *)
val register : ?check:(Ppxlib.structure -> unit) -> string -> unit

(** Whether an item is a test or a fixture, for a [check] with other rules inside tests. *)
val is_test : Ppxlib.structure_item -> bool

(** {1 The pieces, for a ppx that registers its own transformation} *)

(** [let%test], [let%test_unit], [let%prop], [let%golden], [let%fixture], [let%http], [let%browser],
    [let%system], [let%system_manual]. *)
val rules : Ppxlib.Context_free.Rule.t list

(** Append a test for every executable example in a doc comment ([~impl]). *)
val doctests : Ppxlib.structure -> Ppxlib.structure

(** Whether this build drops its tests. *)
val dropped : unit -> bool
