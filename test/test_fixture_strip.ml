(* The production strip removes let%fixture entirely: this module is compiled with
   -hunt-drop (as a release build / a client mirror is). The fixture SHADOWS a production
   value — if it survived the strip, [value] would be the fixture's. *)

let value = "production"
let%fixture value = "fixture"
let%fixture computed () = failwith "a stripped fixture never runs"
let%test "a stripped test never runs" = false

let () =
  if value <> "production" then (prerr_endline "FAIL: let%fixture survived -hunt-drop"; exit 1)
  else if Hunt_unit.count () <> 0 then (prerr_endline "FAIL: a stripped test registered"; exit 1)
  else print_endline "ok   let%fixture and let%test vanish under -hunt-drop"
