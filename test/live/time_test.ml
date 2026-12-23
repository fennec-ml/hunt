(* programs that are told another time of day *)
module Moment = Hunt_unit.Moment

(* the clock that says [s] went on from [t], by no more than has passed [since]; a second for what was rounded *)
let after t ~since s = let late = float_of_string s -. t in late >= -1. && late <= Moment.passed () -. since +. 1.
let is t = after (Hunt_unit.time t)

let started = ref 0.
let new_year = Hunt.App.command ~at_time:"2031-12-31T11:59:30" (fun port -> started := Moment.passed (); [ "app/server.exe"; string_of_int port ])

let () =
  Hunt.Http.(
    suite "an app at another time, and later" ~app:new_year (fun () ->
        let at t = get "/now"; if not (is t ~since:!started (read_text "#app")) then failwith (read_text "#app" ^ " is not " ^ t) in
        get "/remember";
        at "2031-12-31T11:59:30";
        assert (cookie_opt "brief" = Some "1");
        advance 3600.;
        at "2031-12-31T12:59:30";
        assert (cookie_opt "brief" = None && cookie_opt "session" = Some "1")))

let () =
  Hunt.Browser.(
    test "an app's time is its pages' too" ~app:new_year (fun page ->
        let same t page =
          let app = read_text "#app" page and here = read_text "#page" page in
          if not (is t ~since:!started app && is t ~since:!started here) then failwith (Printf.sprintf "the app at %s, its page at %s, not %s" app here t);
          page
        in
        let page = page |> goto "/remember" |> goto "/now" |> same "2031-12-31T11:59:30" in
        assert (read_cookie "brief" page = Some "1");
        let page = page |> advance 3600. |> reload |> same "2031-12-31T12:59:30" in
        assert (read_cookie "brief" page = None && read_cookie "session" page = Some "1");
        page |> another |> goto "/now" |> same "2031-12-31T12:59:30" |> ignore))

let%system "a program at another time" = fun sb ->
  let open Hunt.System in
  let tell = Filename.concat (Sys.getcwd ()) "app/tell.exe" and since = Moment.passed () in
  check "then" (is "1999-05-01" ~since (String.trim (succeed sb ~at_time:"1999-05-01" [ tell ])));
  let now = Option.value (Lazy.force Moment.from_environment) ~default:(Unix.time ()) in
  check "now" (after now ~since (String.trim (succeed sb [ tell ])));
  let p = spawn sb ~at_time:"2040-01-01" ~input:Pipe [ tell; "again" ] in
  let line n =
    let lines () = String.split_on_char '\n' (output p) in
    wait_until (fun () -> List.length (lines ()) > n);
    List.nth (lines ()) (n - 1)
  in
  check "another day" (is "2040-01-01" ~since (line 1));
  advance p 86400.;
  send p "\n";
  check "and the next" (is "2040-01-02" ~since (line 2));
  let clockless = spawn sb ~input:Pipe [ "cat" ] in
  check "one with the machine's clock" (Sys.getenv_opt "HUNT_NOW" <> None || match advance clockless 1. with () -> false | exception Failure m -> contains m "~at_time")

let%system "a program the system keeps to itself says so" = fun sb ->
  let open Hunt.System in
  if Sys.file_exists "/usr/lib/dyld" then
    check "macOS" (match succeed sb ~at_time:"2030-01-01" [ "/bin/date" ] with _ -> false | exception Failure m -> contains m "at_time did not reach /bin/date")
