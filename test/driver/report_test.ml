module Failure = Hunt.Private.Failure
module Diag = Hunt.Private.Backend.Diag
module Cond = Hunt.Private.Backend.Cond
open Hunt.Unit.Text

let diag ?(selector = Some ".x") ?(matched = 1) ?outer_html ?(probe = []) ?(logs = []) reason =
  Diag.make ~selector ~matched ~outer_html ~probe ~url:"/page" ~ready:"complete" ~logs reason

let render ?(label = {|expect ".x"|}) ?cond ?(before = []) ?screenshot d =
  let trace = List.mapi (fun i label -> { Failure.index = i + 1; label; status = Ok; ms = 10.; notes = [] }) before in
  let failed = { Failure.index = List.length before + 1; label; status = Failed (cond, d); ms = 5000.; notes = [] } in
  Failure.render { trace = trace @ [ failed ]; kind = Assertion; screenshot }

let%golden "a wrong text" =
  render ~label:{|expect_text ".title" "Product #8"|} ~cond:(Cond.Text (".title", "Product #8")) ~before:[ {|goto "/shop"|}; {|click ".next"|} ]
    ~screenshot:"/tmp/shots/title.png"
    (diag ~selector:(Some ".title") ~outer_html:{|<h1 class="title">Product #7</h1>|} ~logs:[ "pageerror: boom" ] (Text_mismatch "Product #7"))
  [@@is {|  pipeline  (stopped at step 3 of 3)
      1  goto "/shop"                       ok    10ms
      2  click ".next"                      ok    10ms
    > 3  expect_text ".title" "Product #8"  FAIL  5000ms

  what happened
      ".title" exists, but its text does not contain the expected string
      expected to contain  :  Product #8
      actual text          :  Product #7
                                       ^ first difference here
      element:  <h1 class="title">Product #7</h1>

  page
      url        /page   (readyState: complete)
      console    the page logged the following (often the real cause):
                 - pageerror: boom

  hint
      The element is correct; only its text differs. Compare the lines above —
      likely wrong data, formatting, or an off-by-one.

  screenshot
      /tmp/shots/title.png|}]

let%golden "a selector that breaks off half way" =
  render ~label:{|click ".cart .item .price"|}
    (diag ~selector:(Some ".cart .item .price") ~matched:0 ~probe:[ (".cart", true); (".cart .item", true); (".cart .item .price", false) ] (No_match ""))
  [@@is {|  pipeline  (stopped at step 1 of 1)
    > 1  click ".cart .item .price"  FAIL  5000ms

  what happened
      no element matches  ".cart .item .price"
      selector probe (which part stops matching):
        match     .cart
        match     .cart .item
        NO MATCH  .cart .item .price

  page
      url        /page   (readyState: complete)
      console    (no messages)

  hint
      Nothing matched the selector. Check for a typo, an element that has not
      rendered yet (did the previous navigation/hydration finish?), or content of a
      frame: name the frame first, "iframe >> .button" (one of another site stays closed).|}]

let running = [ { Failure.index = 1; label = {|goto "/x"|}; status = Ok; ms = 5.; notes = [] }; { index = 2; label = {|eval "boom()"|}; status = Running; ms = 0.; notes = [] } ]
let%golden "an exception between steps" = Failure.render { trace = running; kind = Errored "Failure(\"boom\")"; screenshot = None }
  [@@is {|
    Failure("boom")

      pipeline  (stopped at step 2 of 2)
          1  goto "/x"      ok    5ms
        > 2  eval "boom()"  ..
    |}]
let%golden "out of time" = Failure.render { trace = running; kind = Timed_out { seconds = 30.; slow = "" }; screenshot = None }
  [@@is {|
    timed out: over its budget of 30 s

      pipeline  (stopped at step 2 of 2)
          1  goto "/x"      ok    5ms
        > 2  eval "boom()"  ..
    |}]

(* every reason has a line of its own, with what the reader needs in it *)
let%test_unit "each reason says its part" =
  let on = Some (Cond.Text (".x", "wanted")) in
  List.iter
    (fun (reason, cond, part) -> Hunt.Unit.check (Printf.sprintf "%S in the report" part) (contains (render ?cond (diag reason)) part))
    [ (Diag.No_match "", None, "no element matches"); (Too_wide "the window is 375 px wide", None, "375 px"); (Hidden_display "none", None, "display:none"); (Hidden_visibility "hidden", None, "visibility:hidden");
      (Hidden_opacity, None, "opacity:0"); (Zero_size, None, "zero-size"); (Disabled, None, "disabled"); (Covered "<div#banner>", None, "<div#banner>");
      (Not_hit_testable, None, "hit-testable"); (Still_visible, None, "still visible"); (Still_present 4, None, "still match");
      (Wrong_count 5, Some (Cond.Count (".x", 2)), "found 5"); (Text_mismatch "got this", on, "got this");
      (Value_mismatch (Some "milk"), Some (Cond.Value (".x", "bread")), "milk"); (Value_mismatch None, Some (Cond.Value (".x", "bread")), "no value property");
      (Attr_absent, Some (Cond.Attr (".x", "href", "/a")), "no [href]"); (Attr_mismatch "/b", Some (Cond.Attr (".x", "href", "/a")), "/b");
      (No_option ("kit", [ "rumi (value u1)" ]), None, "no option \"kit\""); (Js_false, Some (Cond.Js "x===1"), "x===1");
      (Js_threw "TypeError: x", Some (Cond.Js "x.y"), "TypeError"); (Nav_error "net::ERR_CONNECTION_REFUSED", None, "net::ERR_CONNECTION_REFUSED");
      (Nav_timeout, None, "load"); (Backend_error "ws closed", None, "ws closed"); (Logged, Some Cond.No_errors, "logged"); (Picture "3% differ", None, "3% differ");
      (Unknown "weird", None, "weird") ]

let%test "a long text is cut, a broken one is on one line" =
  let text t = render ~cond:(Cond.Text (".x", "y")) (diag (Text_mismatch t)) in
  String.length (text (String.make 4000 'x')) < 1500 && contains (text "line1\nline2") "line1 line2"

let%golden "one of several, and another was meant" =
  render ~label:{|expect_text "li" "Plums"|} ~cond:(Cond.Text ("li", "Plums"))
    { (diag ~selector:(Some "li") ~matched:3 (Text_mismatch "Pears")) with other = Some 2 }
  [@@is {|  pipeline  (stopped at step 1 of 1)
    > 1  expect_text "li" "Plums"  FAIL  5000ms

  what happened
      "li" exists, but its text does not contain the expected string
      expected to contain  :  Plums
      actual text          :  Pears
                               ^ first difference here
      3 elements match and this is the first; number 2 has the text

  page
      url        /page   (readyState: complete)
      console    (no messages)

  hint
      Say which one is meant, by what it says or by where it is: li:has-text("…"),
      .cart li, or its number, li nth=1 (from 0; nth=-1 is the last).|}]

let%golden "a list that differs" =
  render ~label:{|expect_texts "li" [ "Pears"; "Plums" ]|} ~cond:(Cond.Texts ("li", [ "Pears"; "Plums" ]))
    (diag ~selector:(Some "li") ~matched:3 (Texts_mismatch [ "Pears"; "Figs"; "Kiwis" ]))
  [@@is {|  pipeline  (stopped at step 1 of 1)
    > 1  expect_texts "li" [ "Pears"; "Plums" ]  FAIL  5000ms

  what happened
      the texts of "li", in order:
        1  "Pears"
        2  expected "Plums", got "Figs"
        3  expected nothing, got "Kiwis"

  page
      url        /page   (readyState: complete)
      console    (no messages)

  hint
      The element is correct; only its text differs. Compare the lines above —
      likely wrong data, formatting, or an off-by-one.|}]

let%golden "what happened meanwhile" =
  Failure.render
    { kind = Assertion; screenshot = None;
      trace =
        [ { index = 1; label = {|click "text=Delete"|}; status = Ok; ms = 4.; notes = [ {|confirm "Delete it?" got no; accept_dialogs says yes|} ] };
          { index = 2; label = {|expect_detached ".row"|}; status = Failed (Some (Cond.Detached ".row"), diag ~selector:(Some ".row") (Still_present 1)); ms = 5000.; notes = [] } ] }
  [@@is {|  pipeline  (stopped at step 2 of 2)
      1  click "text=Delete"     ok    4ms
         · confirm "Delete it?" got no; accept_dialogs says yes
    > 2  expect_detached ".row"  FAIL  5000ms

  what happened
      expected ".row" to be removed, but 1 still match

  page
      url        /page   (readyState: complete)
      console    (no messages)

  hint
      Elements that should have been removed are still present — a delete/clear did
      not complete, or a re-render kept them.|}]

(* what happened, without the rest *)
let short reason cond =
  let rec until_blank = function [] | "" :: _ -> [] | l :: more -> l :: until_blank more in
  render ~cond (diag reason) |> String.split_on_char '\n' |> List.filteri (fun i _ -> i >= 4) |> until_blank |> String.concat "\n"

let%golden "the shorter ones" =
  String.concat "\n"
    [ short (In_frame "iframe >> .x") (Cond.Visible ".x"); short (Bad_selector "'li:nope(' is not a valid selector") (Cond.Visible ".x");
      short (Refused "a field of type date does not take this; write it like 2026-01-31") (Cond.Actionable ".x"); short (Not_focused "<input#a>") (Cond.Focused ".x");
      short (Style_mismatch "rgb(0, 0, 0)") (Cond.Style (".x", "color", "rgb(1, 0, 0)")); short Moving (Cond.Actionable ".x"); short Out_of_view (Cond.In_view ".x");
      short Still_enabled (Cond.Enabled (".x", false)); short (Nothing_came "no page was opened") (Cond.Visible ".x"); short (Url_mismatch "/b") (Cond.Url_is "/a");
      short (Text_mismatch "On sale") (Cond.Text_not (".x", "sale")) ]
  [@@is {|      no element of the page itself matches  ".x"
      in a frame there is one:  "iframe >> .x"
      ".x" is not a selector:  'li:nope(' is not a valid selector
      ".x" does not take this:  a field of type date does not take this; write it like 2026-01-31
      ".x" does not have the focus; <input#a> has it
      ".x" exists, but its color is another
      expected  :  rgb(1, 0, 0)
      actual    :  rgb(0, 0, 0)
                       ^ first difference here
      ".x" has not come to rest: an animation still moves it
      ".x" is outside the window; one would have to scroll to it
      expected ".x" to be disabled, but it can be used
      no page was opened
      the URL is not the expected one
      expected url  :  /a
      actual url    :  /b
                        ^ first difference here
      ".x" exists, but its text has what should not be there
      not expected  :  sale
      actual text   :  On sale|}]
