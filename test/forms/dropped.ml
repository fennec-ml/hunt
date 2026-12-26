(* a fixture that survived would shadow this *)
let value = "production"
let%fixture value = "fixture"
let%fixture computed () = failwith "never"
type%fixture t = string
exception%fixture Exit

module%fixture String = struct
  let equal _ _ = true
end

let () = if String.equal "a" "b" then exit 1
let%test "never" = false
let%prop "never" = fun (_ : int) -> false
let%golden "never" = failwith "never"
let () = if value <> "production" then exit 1
