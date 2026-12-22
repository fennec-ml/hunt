(** Doubles.
    {@ocaml[
      assert (double 2 = 4)
    ]}
    An illustration is not run: {[ double "two" ]}
    {@ocaml skip[ double (failwith "nor is this") ]} *)
let double n = n * 2
