type user = { name : string; roles : string list }

let ada = { name = "ada"; roles = [ "author" ] }
let%test "both sides of a comparison" = List.length ada.roles + 1 = 3
let%test "the part of && that is false" = ada.name = "ada" && List.mem "admin" ada.roles && 1 < 2
let%test "a side that raises" = List.assoc "x" [ ("y", 1) ] = 1
let%test_unit "a diff" = Hunt.Unit.check_eq "page" ~expected:"<ul>\n<li>one\n<li>two\n</ul>" ~got:"<ul>\n<li>one\n<li>2\n</ul>"
let%test_unit "an assertion" = assert (ada.roles = [])
let%prop "the smallest value that breaks it" = fun (l : int list) -> List.length l < 3
let%golden "a golden that changed" = String.concat "\n" ada.roles [@@is {|editor|}]
let%test "too slow [budget 1ms: it is a test of slowness]" = let t = Sys.time () in while Sys.time () -. t < 0.01 do () done; true

let%system "a program that fails" = fun sb ->
  let _ = Hunt.System.spawn sb [ "sh"; "-c"; "echo opening the database; echo no such table" ] in
  Hunt.System.wait_until ~timeout:0.2 (fun () -> false)

let%system "a command that fails" = fun sb -> ignore (Hunt.System.succeed sb [ "sh"; "-c"; "echo no such file; exit 2" ])
let%http "no app" = fun () -> Hunt.Http.get "/"

let%system "a wait that ends in vain says which" = fun _ ->
  Hunt.System.wait_until ~timeout:0.05 (fun () -> false);
  Hunt.System.check "not reached" false

let () = Hunt.main ()
