(** Whether this build drops its tests: [-hunt-drop] or [-hunt-keep], else what dune says about inline
    tests, which are disabled in the release profile (and by [(env (_ (inline_tests disabled)))]). *)
val dropped : unit -> bool
