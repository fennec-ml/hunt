let () = Hunt.app (Hunt.App.command (fun port -> [ "app/server.exe"; string_of_int port ]))
