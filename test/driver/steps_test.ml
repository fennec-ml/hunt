module D = Hunt.Private.Driver.Make (Fake)
module Failure = Hunt.Private.Failure
module Diag = Hunt.Private.Backend.Diag
module Cond = Hunt.Private.Backend.Cond

let world set = let w = Fake.world () in set w; w
let page ?base_url ?endpoints w = D.page ~backend:w ~now:(fun () -> 0.) ?base_url ?endpoints ~timeout:1. ()

(* the steps [body] got through, the failed one last *)
let trace w body =
  let p = page w in
  (try ignore (body p) with D.Step_failed -> ());
  D.trace p

let failure w body =
  List.find_map (fun (s : Failure.step) -> match s.status with Failed (c, d) -> Some (c, d.Diag.reason) | _ -> None) (trace w body)

let reason w body = Option.map snd (failure w body)
let fails p body = try ignore (body p); false with D.Step_failed -> true

(* ── what a step does ── *)

let%test "a scope goes before every selector inside it" =
  let w = world (fun w -> w.visible <- [ ".cart >> .checkout" ]) in
  ignore (page w |> D.within ".cart" (D.click ".checkout"));
  w.clicked = [ ".cart >> .checkout" ]

let%test "a click, and what it brings about" =
  let w = world (fun w -> w.visible <- [ ".btn" ]; w.on_action <- (fun w -> w.visible <- ".result" :: w.visible)) in
  reason w (fun p -> p |> D.click ".btn" |> D.expect_visible ".result") = None

let%test "more time, from here on" =
  let w = world (fun w -> w.visible <- [ ".a" ]) in
  ignore (page w |> D.expect_visible ".a" |> D.wait_up_to 9. |> D.expect_visible ".a" |> D.click ".a");
  List.rev w.patience = [ 1.; 9.; 9. ]

let%test "type_enter fills, then presses" =
  let w = world (fun w -> w.visible <- [ ".inp" ]) in
  ignore (page w |> D.type_enter ".inp" "milk");
  w.filled = [ (".inp", "milk") ] && w.pressed = [ (".inp", "Enter") ]

let%test "an upload needs its input present, not visible" =
  let w = world (fun w -> w.counts <- [ ("input", 1) ]) in
  ignore (page w |> D.upload "input" ~filename:"notes.bin" "x");
  w.uploaded = [ ("input", "notes.bin", "application/octet-stream", "x") ] && fails (page (Fake.world ())) (D.upload "input" ~filename:"a" "x")

let%test "a drag needs both ends" =
  let both = world (fun w -> w.visible <- [ "a"; "b" ]) and one = world (fun w -> w.visible <- [ "a" ]) in
  ignore (page both |> D.drag "a" "b");
  both.dragged = [ ("a", "b") ] && fails (page one) (D.drag "a" "b") && one.dragged = []

let%test "what is held comes up again, and what waited goes, even if a step fails" =
  let w = world (fun w -> w.visible <- [ ".a" ]) in
  fails (page w) (D.hold ".a" (D.click ".b")) && w.pressed = [ ("", "mouse up"); (".a", "mouse down") ]
  && fails (page w) (D.unanswered (D.click ".b")) && w.said = [ "sent off" ]

let%test "again, until it works" =
  let w = world (fun w -> w.visible <- [ ".a" ]; w.on_action <- (fun w -> if List.length w.clicked = 3 then w.visible <- [ ".a"; ".menu" ])) in
  let steps = trace w (fun p -> p |> D.repeat (D.click ".a") ~until:(D.expect_visible ".menu") |> D.click ".a") in
  List.length w.clicked = 4 && List.length steps = 3

let%test "what every page starts with is not in the report" =
  let w = world (fun w -> w.visible <- [ ".a" ]) in
  let p = D.page ~backend:w ~now:(fun () -> 0.) ~prepare:(fun p -> p |> D.click ".a" |> D.wait_up_to 9.) ~timeout:1. () in
  ignore (D.click ".a" p);
  List.length w.clicked = 2 && List.length (D.trace p) = 1 && w.patience = [ 9.; 1. ]

let%test "reading" =
  let w = world (fun w -> w.counts <- [ (".row", 2) ]; w.texts <- [ ("h1", "Hi") ]) in
  D.read_count ".row" (page w) = 2 && D.read_text "h1" (page w) = "Hi"

let%test "the window's size" =
  let w = Fake.world () in
  ignore (page w |> D.resize 375 812);
  w.size = (375, 812)

let%test "what the page did meanwhile stands with the step" =
  let w = world (fun w -> w.visible <- [ ".x" ]; w.on_action <- (fun w -> w.said <- [ "alert \"Hi\"" ])) in
  List.map (fun (s : Failure.step) -> s.notes) (trace w (fun p -> p |> D.click ".x" |> D.expect_visible ".x")) = [ [ "alert \"Hi\"" ]; [] ]

let%test "remembered: the steps once, then the result" =
  let times = ref 0 in
  let ada = D.remembered "ada" (fun p -> incr times; p |> D.goto "/home") in
  let a = Fake.world () and b = Fake.world () in
  ignore (page ~base_url:"http://x" a |> ada); ignore (page ~base_url:"http://x" b |> ada); ignore (page ~base_url:"http://y" b |> ada);
  !times = 2 && a.url = "http://x/home" && b.url = "http://y/home"

(* ── addresses ── *)

let%fixture endpoints = [ ("press", "http://localhost:8201"); ("desk", "http://localhost:8202") ]

let went ?host ?endpoint path =
  let w = Fake.world () in
  ignore (page ~base_url:"http://localhost:8200" ~endpoints w |> D.goto ?host ?endpoint path);
  w.url

let%test "a path goes to the app" = went "/products" = "http://localhost:8200/products"
let%test "host changes the name only" = went ~host:"admin.localhost" "/login" = "http://admin.localhost:8200/login"
let%test "endpoint is another address" = went ~endpoint:"desk" "/new" = "http://localhost:8202/new"

let%test "an unknown endpoint names the known ones" =
  let p = page ~endpoints (Fake.world ()) in
  fails p (D.goto ~endpoint:"nope" "/x")
  && match D.trace p with [ { status = Failed (_, { reason = Backend_error m; _ }); _ } ] -> Hunt.Unit.(contains m "press" && contains m "desk") | _ -> false

let%test "another user: a page apart, in the same report" =
  let w = Fake.world () in
  let ada = page ~base_url:"http://localhost:8200" w in
  let bob = D.another ~name:"bob" ada in
  ignore (bob |> D.goto "/room");
  ignore (ada |> D.goto "/lobby");
  w.url = "http://localhost:8200/lobby" && (D.backend bob).url = "http://localhost:8200/room"
  && List.map (fun (s : Failure.step) -> s.label) (D.trace ada) = [ "bob › another page"; {|bob › goto "/room"|}; {|goto "/lobby"|} ]

(* ── why a step fails ── *)

let%test "nothing there" = reason (Fake.world ()) (D.wait_visible ".x") = Some (No_match "")

let%test "there, but not to be used" =
  List.for_all
    (fun why -> reason (world (fun w -> w.texts <- [ (".x", "hi") ]; w.hidden <- [ (".x", why) ])) (D.click ".x") = Some why)
    [ Diag.Hidden_display "none"; Hidden_opacity; Disabled; Covered "<div#overlay>" ]

let%test "still there" =
  reason (world (fun w -> w.visible <- [ ".x" ])) (D.expect_hidden ".x") = Some Still_visible
  && reason (world (fun w -> w.counts <- [ (".x", 3) ])) (D.expect_detached ".x") = Some (Still_present 3)

let%test "there, and different" =
  let w = world (fun w ->
      w.visible <- [ ".x" ]; w.texts <- [ (".x", "Loading") ]; w.values <- [ (".x", "milk") ]; w.attrs <- [ (".x", "href", "/x") ];
      w.checked <- [ (".x", true) ]; w.counts <- [ (".row", 2) ]; w.url <- "/home"; w.logs <- [ "boom" ])
  in
  let gives why step = reason w step = Some why in
  gives (Text_mismatch "Loading") (D.expect_text ".x" "Ready")
  && gives (Value_mismatch (Some "milk")) (D.expect_value ".x" "bread")
  && gives (Checked_mismatch true) (D.expect_unchecked ".x")
  && gives (Attr_mismatch "/x") (D.expect_attr ".x" "href" "/y")
  && gives Attr_absent (D.expect_attr ".x" "title" "t")
  && gives (Wrong_count 2) (D.expect_count ".row" 5)
  && gives (Url_mismatch "/home") (D.expect_url "/checkout")
  && gives Js_false (D.expect_js "x === 1")
  && gives Logged D.expect_no_errors

let%test "a failed step keeps what it expected" =
  let w = world (fun w -> w.texts <- [ (".x", "Loading") ]) in
  match failure w (D.expect_text ".x" "Ready") with Some (Some (Cond.Text (".x", "Ready")), _) -> true | _ -> false

let%test "the steps after a failed one do not run" =
  let w = world (fun w -> w.visible <- [ "b" ]) in
  List.length (trace w (fun p -> p |> D.click "a" |> D.click "b")) = 1 && w.clicked = []
