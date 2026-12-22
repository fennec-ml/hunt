let () = Hunt.app (Hunt.App.command (fun port -> [ "app/server.exe"; string_of_int port ]))

let () = Hunt.Browser.optional ()

(* in every page, whoever opens it *)
let () = Hunt.Browser.(always (before_load "window.always = true"))
