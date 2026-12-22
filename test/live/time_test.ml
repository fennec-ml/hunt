(* programs that are told another time of day *)

let new_year = Hunt.App.command ~at_time:"2031-12-31T11:59:30" (fun port -> [ "app/server.exe"; string_of_int port ])
let near a b = Float.abs (a -. b) < 20.
let is t s = near (float_of_string s) (Hunt_unit.time t)

let () =
  Hunt.Http.(
    suite "an app at another time, and later" ~app:new_year (fun () ->
        let at t = get "/now"; if not (is t (read_text "#app")) then failwith (read_text "#app" ^ " is not " ^ t) in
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
          if not (is t app && is t here) then failwith (Printf.sprintf "the app at %s, its page at %s, not %s" app here t);
          page
        in
        let page = page |> goto "/remember" |> goto "/now" |> same "2031-12-31T11:59:30" in
        assert (read_cookie "brief" page = Some "1");
        let page = page |> advance 3600. |> reload |> same "2031-12-31T12:59:30" in
        assert (read_cookie "brief" page = None && read_cookie "session" page = Some "1");
        page |> another |> goto "/now" |> same "2031-12-31T12:59:30" |> ignore))

let%system "a program at another time" = fun sb ->
  let open Hunt.System in
  let time ?at_time () = float_of_string (String.trim (succeed sb ?at_time [ Filename.concat (Sys.getcwd ()) "app/tell.exe" ])) in
  check "then" (near (time ~at_time:"1999-05-01" ()) (Hunt_unit.time "1999-05-01"));
  check "now" (near (time ()) (Unix.time ()));
  let p = spawn sb ~at_time:"2040-01-01" ~input:Pipe [ Filename.concat (Sys.getcwd ()) "app/tell.exe"; "again" ] in
  wait_output p "2208988800";
  advance p 86400.;
  send p "\n";
  wait_output p "2209075200";
  let clockless = spawn sb ~input:Pipe [ "cat" ] in
  check "one with the machine's clock" (Sys.getenv_opt "HUNT_NOW" <> None || match advance clockless 1. with () -> false | exception Failure m -> contains m "~at_time")

let%system "a program the system keeps to itself says so" = fun sb ->
  let open Hunt.System in
  if Sys.file_exists "/usr/lib/dyld" then
    check "macOS" (match succeed sb ~at_time:"2030-01-01" [ "/bin/date" ] with _ -> false | exception Failure m -> contains m "at_time did not reach /bin/date")
