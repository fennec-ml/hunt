let () = ignore (Forms.Doc_example.double 1)
let ran = ref 0
let%test "its own" = incr ran; true
let () = Hunt_unit.test "by hand" (fun () -> incr ran; true)

let () =
  let code = Hunt_unit.run () in
  exit (if code = 0 && !ran = 2 then 0 else 1)
