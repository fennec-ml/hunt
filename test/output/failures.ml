type user = { name : string; roles : string list }

let ada = { name = "ada"; roles = [ "author" ] }
let%test "both sides of a comparison" = List.length ada.roles + 1 = 3
let%test "the part of && that is false" = ada.name = "ada" && List.mem "admin" ada.roles && 1 < 2
type state = Active | Gone of string

let find = function 1 -> Some (Gone "yesterday") | 2 -> Some Active | _ -> None
let%test "what the arguments of a call were" = let title = "Dune " ^ "beds" in String.starts_with ~prefix:"dune" title
let%test "a constructor" = find 1 = Some Active
let state n : state = if n > 0 then Active else Gone "early"
let%test "a function with its type" = state 0 = state 1
let%test "a value defined here" = ada = { ada with roles = [] }
let%test "a result" = (if ada.roles = [] then Ok 1 else Error "no roles") = Ok 1
let%test "the element that breaks it" = List.for_all (fun (text, n) -> int_of_string text = n) [ ("1", 1); ("0x10", 10); ("3", 3) ]
let%test "neither" = String.length ada.name > 9 || List.mem "admin" ada.roles
let%test "not" = not (List.mem "author" ada.roles)
let%test "the wrong exception" = Hunt.Unit.raised (fun () -> List.assoc 1 []) = Some (Failure "hd")
let%test_unit "not here" = Hunt.Unit.skip "needs a printer"
let%test "a side that raises" = List.assoc "x" [ ("y", 1) ] = 1
let%test_unit "a diff" = Hunt.Unit.check_eq "page" ~expected:"<ul>\n<li>one\n<li>two\n</ul>" ~got:"<ul>\n<li>one\n<li>2\n</ul>"
let%test_unit "an assertion" = assert (ada.roles = [])
let%prop "the smallest value that breaks it" = fun (l : int list) -> List.length l < 3
type op = Add of { key : string; weight : float } | Remove of string | Clear
let%prop "the calls that break it" = fun (ops : op list) -> not (List.mem Clear ops) || List.length ops < 2
let%golden "a golden that changed" = String.concat "\n" ada.roles [@@is {|editor|}]
let work ms = let t = Sys.time () in while Sys.time () -. t < ms /. 1000. do () done
let%test "too slow [budget 1ms: it is a test of slowness]" = work 10.; true

(* a second run, for its time, finds another world than the first; this one has the time, for it is on a slow machine *)
let seen = Hashtbl.create 2
let once what ms = work ms; let first = not (Hashtbl.mem seen what) in Hashtbl.replace seen what (); first
let%test "true once [budget 100ms: it takes a little more]" = once "this" 110.
let%test "true once, and too slow [budget 10ms: it takes more]" = once "that" 110.

let%system "a program that fails" = fun sb ->
  let p = Hunt.System.spawn sb [ "sh"; "-c"; "echo opening the database; echo no such table" ] in
  ignore (Hunt.System.wait_exit p () : Unix.process_status);
  Hunt.System.wait_until ~timeout:0.05 (fun () -> false)

let%system "a command that fails" = fun sb -> ignore (Hunt.System.succeed sb [ "sh"; "-c"; "echo no such file; exit 2" ])
let%system "a command that should have" = fun sb -> ignore (Hunt.System.refuse sb ~code:2 [ "sh"; "-c"; "echo fine" ])
let%http "no app" = fun () -> Hunt.Http.get "/"

let%system "elsewhere" = fun _ -> Hunt.Unit.skip "needs Linux"
let%system "a wait that ends in vain says which" = fun _ ->
  Hunt.System.wait_until ~timeout:0.05 (fun () -> false);
  Hunt.System.check "not reached" false

let () = Hunt.main ()
