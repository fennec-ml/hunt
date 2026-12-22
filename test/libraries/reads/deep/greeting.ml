let%test "a file beside the dune file" = String.trim (Hunt_unit.Build.read "greeting.txt") = "hello"
