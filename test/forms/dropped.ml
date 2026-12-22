(* a fixture that survived would shadow this *)
let value = "production"
let%fixture value = "fixture"
let%fixture computed () = failwith "never"
let%test "never" = false
let%prop "never" = fun (_ : int) -> false
let%golden "never" = failwith "never"
let () = if value <> "production" then exit 1
