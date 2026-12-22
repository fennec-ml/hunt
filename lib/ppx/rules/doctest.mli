(** Examples in doc comments that run.

    A [{@ocaml[ … ]}] block of an [.ml] file renders in the documentation and runs as a test, in the scope of
    its module. A plain [{[ … ]}] block stays an illustration, and so does [{@ocaml skip[ … ]}]. *)

val expand : Ppxlib.structure -> Ppxlib.structure
