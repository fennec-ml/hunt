module Source = Hunt_unit.Source

let%test "replacing several spans at once" =
  Source.replace "one\ntwo\nthree\n" [ ("1:0-1:3", "1"); ("3:0-3:5", "3") ] = "1\ntwo\n3\n"

let%test "inserting at a point" = Source.replace "let x = 1\n" [ ("1:9-1:9", " (* one *)") ] = "let x = 1 (* one *)\n"
