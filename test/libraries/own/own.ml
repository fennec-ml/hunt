let%test "in its own runner" = Filename.basename (Filename.dirname Sys.executable_name) = ".own.inline-tests"
