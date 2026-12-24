open Hunt.Browser

let%browser "a click, and what comes of it later" = fun page ->
  page |> goto "/shop" |> click ".add" |> click ".add" |> expect_text ".count" "2"
  |> click ".slow" |> expect_visible ".late" |> click ".gone" |> expect_detached ".gone" |> expect_no_errors |> ignore

let%browser "things by the names a person uses" = fun page ->
  page |> goto "/" |> click "text=Shop" |> expect_url "/shop"
  |> fill "label=Your name" "Rumi" |> expect_value "[name=name]" "Rumi"
  |> fill "label=Colour" "Green" |> expect_value "#color" "g"
  |> click "label=Gift" |> expect_checked ".gift"
  |> click ".cart text=Remove" |> expect_js "location.hash === '#removed'" |> ignore

(* selector.ml reads the page's HTML, page.js the page *)
let%browser "both readers of selectors find the same" = fun page ->
  let same path selectors =
    let html = page |> goto path |> eval_get "document.documentElement.outerHTML" in
    List.iter (fun s -> Hunt.Unit.check_eq (path ^ " " ^ s) ~expected:(Hunt.Unit.Page.texts s html) ~got:(read_texts s page)) selectors
  in
  same "/desk"
    [ "link=Orders"; "role=link"; "navigation=Main >> link^=Ord"; "region=Cart >> button^=Card"; "button=Card Pay"; ".pay button*=Pay"; "dialog=Delete it? >> button=Yes";
      "button=Submit"; "button=Close"; "textbox=Mail"; "role=alert"; "button=Save"; "button^=Save"; "button^=Save nth=-1"; "table=Orders >> row=Ada 12"; "cell=12"; "text^=Del";
      "text*=let"; "label^=Ma"; "a[href='/x button=Save']"; "heading=Cart"; "role=button"; "group=Size >> radio=Small"; "text*=a"; "role=nothing"; "button=" ];
  same "/shop" [ "text=Remove"; "button=Add to cart"; "combobox=Colour"; "checkbox*=Gi"; ".cart text=Remove"; "label=Your name"; "option=Red"; "role=listitem" ]

let%browser "a click by role" = fun page ->
  page |> goto "/shop" |> click "button=Add to cart" |> expect_text ".count" "1" |> check "checkbox=Gift" |> fill "textbox^=Your" "Ada" |> expect_value "[name=name]" "Ada" |> ignore

let%browser "the keyboard" = fun page ->
  page |> goto "/shop" |> press ".gift" "Space" |> expect_checked ".gift"
  |> press "[name=name]" "a" |> expect_value "[name=name]" "a"
  |> type_enter "[name=q]" "pears" |> expect_url "/found?q=pears" |> expect_text "p" "Results for pears" |> ignore

let%browser "files and dragging" = fun page ->
  page |> goto "/shop" |> upload "[name=cv]" ~filename:"cv.txt" ~content_type:"text/plain" "seven years" |> expect_text ".file" "cv.txt:text/plain:seven years"
  |> drag ".card" ".b" |> expect_count ".b .card" 1 |> fill ".editor" "note" |> expect_text ".editor" "note" |> ignore

let%browser "two people" = fun ada ->
  let bob = another ~name:"bob" ada in
  let login name page = page |> goto "/login" |> fill "[name=name]" name |> fill "[name=password]" "right" |> press "[name=password]" "Enter" |> expect_text ".hello" name |> ignore in
  login "ada" ada; login "bob" bob;
  ada |> goto "/home" |> expect_text ".hello" "ada" |> ignore

let%browser "a clock that stands still" = fun page ->
  page |> at_time "2026-01-02T09:00:00Z" |> goto "/shop" |> expect_text "time" "2026-01-02T09:00:00.000Z" |> ignore

let%browser "a picture of something that moves" = fun page ->
  page |> resize 400 300 |> goto "/moving" |> expect_screenshot "moving" |> expect_screenshot "square" ~selector:"div" |> ignore

let said text = expect_text_is "#said" text

(* the reason a step gives, on a page that goes on afterwards *)
let refuses step page =
  match step (wait_up_to 0.2 page) with (_ : page) -> Hunt.Unit.fail "the step passed" | exception _ -> ()

let%browser "questions of the page" = fun page ->
  page |> goto "/workshop" |> click "#ask" |> said "false" |> expect_dialog "Delete" |> accept_dialogs ~typing:"Rumi" |> click "#ask" |> said "true"
  |> click "#name" |> said "Rumi" |> dismiss_dialogs |> click "#name" |> said "null" |> click "#tell" |> said "told" |> ignore

let%browser "every way to click" = fun page ->
  page |> goto "/workshop" |> double_click "#twice" |> said "twice true" |> right_click "#twice" |> said "right" |> click ~holding:"Shift" "#twice" |> said "shift"
  |> expect_hidden ".menu i" |> hover ".menu" |> expect_visible ".menu i" |> check "label=Fancy" |> said "box true" |> check "label=Fancy" |> expect_checked "label=Fancy"
  |> uncheck "label=Fancy" |> said "box false" |> drag ".grip" ".slot" |> said "dropped" |> expect_text ".slot" "over" |> ignore

let%browser "a click that would miss is aimed again" = fun page -> page |> goto "/fleeing" |> click "#b" |> said "caught, 0 wrong" |> ignore

let%browser "one of several" = fun page ->
  page |> goto "/workshop" |> click {|li:has-text("Plums") button|} |> said "Plums" |> click "li nth=0 >> text=Remove" |> said "Pears"
  |> within "li nth=1" (click "text=Remove") |> said "Plums" |> expect_texts "li" [ "Pears Remove"; "Plums Remove" ] |> expect_count "li" 3 |> ignore;
  Hunt.Unit.check "seen" (is_visible "li" page && not (is_visible "li nth=2" page));
  Hunt.Unit.check_eq "texts" ~expected:[ "Remove"; "Remove"; "Remove" ] ~got:(read_texts "li button" page)

let%browser "shadow roots and frames" = fun page ->
  page |> goto "/workshop" |> click "text=Deep" |> said "deep" |> fill "label=Secret" "x" |> expect_value ".host input" "x"
  |> expect_text "iframe >> p" "inside" |> click "iframe >> text=Results for inside" |> ignore

let%browser "typing" = fun page ->
  page |> goto "/workshop" |> type_text "[name=keys]" "bü" |> expect_value "[name=keys]" "abü" |> expect_js "document.title === 'Denbü'" |> expect_focused "[name=keys]"
  |> press "[name=keys]" "Mod+k" |> said "search" |> press "[name=keys]" "Mod+a" |> press "[name=keys]" "Shift+z" |> expect_value "[name=keys]" "Z"
  |> press "[name=keys]" "Tab" |> expect_focused "[name=day]" |> fill "[name=day]" "2026-01-31" |> blur "[name=day]" |> refuses (expect_focused "[name=day]")

let%browser "what a field does not take" = fun page ->
  page |> goto "/workshop" |> refuses (fill "[name=day]" "31.1.2026"); page |> refuses (fill "[name=fixed]" "2"); page |> refuses (fill "[name=box]" "2");
  page |> refuses (click "li:nope("); page |> refuses (fill "h1" "2")

let%browser "the state of things" = fun page ->
  page |> goto "/workshop" |> expect_disabled "[name=off]" |> expect_enabled "[name=keys]" |> expect_no_text "h1" "Shop" |> expect_style ".far" "color" "rgb(1, 2, 3)"
  |> expect_url_is "/workshop" |> refuses (expect_in_view ".far"); page |> scroll_to ".far" |> expect_in_view ".far" |> ignore

let%browser "there and back" = fun page ->
  page |> goto "/workshop" |> click "text=Away" |> expect_url "gone" |> back |> expect_url_is "/workshop" |> forward |> expect_url "gone" |> reload |> expect_text "p" "gone"
  |> eval "history.pushState({}, '', '/pushed')" |> back |> expect_url "gone" |> back |> refuses back

let%browser "a new tab, and a file" = fun page ->
  let page = goto "/workshop" page in
  let tab = page |> opened_by (click "text=In a new tab") in
  tab |> expect_text "p" "Results for new" |> expect_no_errors |> ignore;
  let file = page |> downloaded_by (click "text=Export") in
  Hunt.Unit.check_eq "file" ~expected:("fruit.csv", "pears,2\n") ~got:(file.filename, file.data);
  page |> click "#twice" |> ignore

let%browser "a popup that talks to its opener [window]" = fun page ->
  let page = goto "/workshop" page in
  page |> opened_by (click "text=Popup") |> click "text=Tell" |> ignore;
  page |> said "from the popup" |> ignore;
  page |> opened_by (click "text=In a new tab") |> expect_text "p" "Results for new" |> ignore

let%browser "time that passes" = fun page ->
  page |> at_time "2026-01-02T09:00:00Z" |> goto "/idle" |> advance 599. |> said "here" |> expect_js "document.title === '9'" |> advance 1. |> said "signed out"
  |> expect_text "time" "2026-01-02T09:10:00.000Z" |> expect_js "typeof Date() === 'string' && new Date(0) instanceof Date && new Date().constructor === Date"
  |> eval "window.ticks = 0; window.i = setInterval(() => { if (++ticks === 4) clearInterval(i) }, 5)" |> expect_js "ticks === 4" |> ignore

let%browser "other places" = fun page ->
  page |> surroundings ~dark:true ~reduced_motion:true ~mobile:true ~locale:"de-DE" ~timezone:"Asia/Tokyo" ~location:(48.5, 9.) |> resize 375 700 |> goto "/place"
  |> said "1 1 1 de-DE Asia/Tokyo 1.234,5" |> expect_js "document.title === '48.5'" |> surroundings ~dark:false
  |> expect_js "matchMedia('(prefers-color-scheme: light)').matches && matchMedia('(prefers-reduced-motion: reduce)').matches"
  |> surroundings ~offline:true |> refuses (goto "/")

let%browser "and none of that is left" = fun page -> page |> goto "/place" |> expect_text "#said" "0 0 0 en-US" |> ignore

let%browser "answers that the test gives" = fun page ->
  let seen = ref [] in
  page
  |> intercept "/prices" (fun r -> seen := (r.meth, r.query, "") :: !seen; Hunt.Stub.reply ~status:500 "none")
  |> intercept "https://pay.example/*" (fun r -> seen := (r.meth, [], r.body) :: !seen; Hunt.Stub.reply "paid")
  |> goto "/pays" |> said "500 none" |> expect_js "document.title === 'paid'"
  |> intercept "https://pay.example/*" (fun _ -> Hunt.Stub.hang_up) |> reload |> expect_js "document.title === 'unreachable'" |> ignore;
  Hunt.Unit.check "asked" (List.mem ("GET", [ ("day", "1") ], "") !seen && List.mem ("PUT", [], "x") !seen)

let%browser "what does not load is an error" = fun page -> page |> goto "/holes" |> refuses expect_no_errors

let logins = Atomic.make 0

let ada =
  remembered "ada" (fun page ->
      Atomic.incr logins;
      page |> goto "/login" |> fill "[name=name]" "ada" |> fill "[name=password]" "right" |> click "text=Log in" |> expect_text ".hello" "ada"
      |> eval "localStorage.theme = 'dark'")

let her_page page =
  page |> ada |> expect_url_is "/home" |> expect_js "localStorage.theme === 'dark'" |> goto "/home" |> expect_text ".hello" "ada" |> ignore;
  Hunt.Unit.check_eq "cookie" ~expected:(Some "ada") ~got:(read_cookie "session" page);
  Hunt.Unit.check_eq "logins" ~expected:1 ~got:(Atomic.get logins)

let%browser "a login that is remembered" = her_page
let%browser "by the next one" = her_page
let%browser "a cookie of the test's own" = fun page -> page |> set_cookie "session" "eve" |> goto "/home" |> expect_text ".hello" "eve" |> ignore

let%browser "reading" = fun page ->
  page |> goto "/shop" |> expect_attr ".off" "disabled" "" |> ignore;
  Hunt.Unit.check_eq "count" ~expected:2 ~got:(read_count "section" page);
  Hunt.Unit.check_eq "url" ~expected:"/shop" ~got:(read_url page)

(* Pages of one run take turns in the same browser context, so this is worth asking more than once. *)
let nothing_is_left page =
  let left =
    {|(async () => [document.cookie, localStorage.length, sessionStorage.length, window.name, history.length,
        (await indexedDB.databases()).length, (await caches.keys()).length, (await navigator.serviceWorker.getRegistrations()).length,
        (await Array.fromAsync((await navigator.storage.getDirectory()).keys())).length,
        (await navigator.storageBuckets?.keys() ?? []).length].join())()|}
  in
  let leave =
    {|(async () => {
        document.cookie = "a=1"; localStorage.a = 1; sessionStorage.a = 1; window.name = "n"; history.pushState({}, "", "#z");
        await (await caches.open("c")).put("/k", new Response("v"));
        await (await navigator.storage.getDirectory()).getFileHandle("f", { create: true });
        const bucket = await navigator.storageBuckets?.open("b");
        await (await bucket?.caches.open("c"))?.put("/k", new Response("v"));
        await navigator.serviceWorker.register("/worker.js");
        await new Promise(done => { const q = indexedDB.open("d", 1); q.onsuccess = () => { q.result.close(); done() } });
        addEventListener("pagehide", () => { localStorage.late = 1 });
        return "left" })()|}
  in
  page |> goto "/shop" |> ignore;
  Hunt.Unit.check_eq "left by the test before" ~expected:",0,0,,2,0,0,0,0,0" ~got:(eval_get left page);
  Hunt.Unit.check_eq "stored" ~expected:"left" ~got:(eval_get leave page)

let%browser "nothing is left behind" = nothing_is_left
let%browser "nor by this one" = nothing_is_left
let%browser "a page that opens another" = fun page -> nothing_is_left page; ignore (eval_get "String(window.open('/login'))" page)
let%browser "nor by that" = nothing_is_left
let%browser "nor in the end" = nothing_is_left

(* A page that asks without an end, and after its test not once more, in the time that a hundred questions take here. *)
let%browser "a second page that never stops" = fun page ->
  another page |> goto "/" |> eval "(async () => { for (;;) await fetch('/ask') })(), 0" |> expect_js "fetch('/asked').then(async (r) => await r.text() > 0)" |> ignore

let%browser "stops with its test" = fun page ->
  page |> goto "/"
  |> expect_js {|(async () => {
       const asked = async () => (await fetch("/asked")).text(), before = await asked();
       for (let i = 0; i < 100; i++) await asked();
       return await asked() === before })()|} |> ignore

let%browser "what a page shows before the answer" = fun page ->
  let page = page |> goto "/counter" |> expect_text "#open" "open" in
  page |> unanswered (fun page -> page |> click "button=Pay" |> said "Paying" |> expect_disabled "button=Pay") |> said "Paid: pay 12"
  |> unanswered ~only:"order" (fun page -> page |> click "button=Order" |> said "got ping") |> said "got order 1"
  |> unanswered (fun page -> page |> click "button=Order" |> said "Sending" |> goto "/counter") |> expect_text "#open" "open" |> ignore;
  Hunt.Unit.check_eq "sent since" ~expected:[] ~got:(read_sent "order" page);
  page |> click "button=Order" |> said "got order 1" |> ignore;
  Hunt.Unit.check_eq "sent" ~expected:[ "order 1" ] ~got:(read_sent "order" page)

let%browser "a button that is held" = fun page ->
  page |> goto "/counter" |> hold "button=Hold to send" (said "Sent") |> expect_js "document.title === 'up'"
  |> eval "patience = 1e8" |> click "button=Hold to send" |> said "Hold on" |> ignore (* however long a click takes here *)

let%browser "a button that is not ready" = fun page -> page |> goto "/counter" |> repeat (click "button=Menu") ~until:(said "menu") |> ignore

(* what a page does with a passkey: make one, sign with it, and say whether the device knew who holds it *)
let%browser "a passkey is made and signs" = fun page ->
  let bytes = "{ const bytes = new Uint8Array(32); " in
  let signs verifies =
    let page = another page |> passkeys ~verifies |> goto "/" in
    let made =
      eval_get (bytes ^ {|navigator.credentials.create({ publicKey: { challenge: bytes, rp: { name: "x" }, user: { id: bytes, name: "ada", displayName: "Ada" },
        pubKeyCredParams: [{ type: "public-key", alg: -7 }], authenticatorSelection: { residentKey: "required" } } }).then((c) => { made = c.rawId; return c.id }) }|}) page
    in
    let used = eval_get (bytes ^ {|navigator.credentials.get({ publicKey: { challenge: bytes, allowCredentials: [{ type: "public-key", id: made }] } }).then((c) => c.id + " " + ((new Uint8Array(c.response.authenticatorData)[32] & 4) > 0)) }|}) page in
    Hunt.Unit.check_eq "signed by" ~expected:(Printf.sprintf "%s %b" made verifies) ~got:used
  in
  signs true; signs false

let%browser "a clipboard of its own" = fun page ->
  let copied text = Hunt.Unit.check_eq "copied" ~expected:text ~got:(read_clipboard page) in
  page |> goto "/counter" |> click "button=Copy" |> ignore;
  copied "code 7";
  page |> press "textarea" "Mod+v" |> expect_value "textarea" "code 7" |> paste "textarea" "!" |> expect_value "textarea" "code 7!" |> paste ".drop" "a file" |> said "pasted a file"
  |> press "textarea" "Mod+a" |> press "textarea" "Mod+x" |> expect_value "textarea" "" |> ignore;
  copied "code 7!"

let%browser "in the background, and something stored" = fun page ->
  page |> before_load "localStorage.setItem('draft', 'half a letter')" |> goto "/counter" |> expect_text "#stored" "half a letter"
  |> surroundings ~hidden:true |> said "hidden" |> surroundings ~hidden:false |> said "visible"
  |> surroundings ~offline:true |> expect_text "#open" "closed" |> ignore

let%browser "as wide as the window" = fun page ->
  page |> goto "/wide" |> expect_fits |> resize 375 700 |> refuses expect_fits; page |> within "h1" expect_fits |> goto "/shop" |> expect_fits |> ignore

let%browser "no internet" = fun page ->
  page |> refuses (goto "https://example.com/"); page |> goto ~host:"den.test" "/desk" |> expect_visible "heading=Cart" |> ignore

let%browser "what every page starts with" = fun page ->
  let always = expect_js "window.always" in
  page |> goto "/workshop" |> always |> another |> goto "/" |> always |> ignore;
  page |> opened_by (click "text=In a new tab") |> always |> ignore

let%browser "a picture to look at" = fun page ->
  page |> resize 375 300 |> goto "/shop" |> picture "shop" |> picture ~full:true "shop whole" |> picture ~selector:".cart" "cart" |> ignore

let%browser "a request that is seen, and goes on" = fun page ->
  let asked = ref 0 in
  page
  |> intercept "/found" (fun _ -> incr asked; if !asked = 2 then Hunt.Stub.hang_up else Hunt.Stub.pass)
  |> goto "/shop"
  |> expect_js "fetch('/found?q=a').then((r) => r.ok)"
  |> expect_js "fetch('/found?q=a').then(() => false, () => true)"
  |> refuses (expect_js "Promise.resolve(false)");
  assert (!asked = 2);
  page |> refuses (expect_js "Promise.reject(new Error('no'))")

(* A slow machine waits longer, for the same answer: what a script does is not done twice. *)
let%browser "an answer that comes after the step's time" = fun page ->
  let asked = ref 0 in
  let page = page |> intercept "/found" (fun _ -> incr asked; Hunt.Stub.(after 0.4 pass)) |> goto "/shop" |> wait_up_to 0.3 in
  ignore (Hunt.Unit.with_env [ ("HUNT_SLOWNESS", "50") ] (fun () -> expect_js "fetch('/found?q=a').then((r) => r.ok)" page));
  Hunt.Unit.check_eq "asked" ~expected:1 ~got:!asked

let%browser "requests beside the page" = fun page ->
  Hunt.Http.(post "/login" ~form:[ ("name", "ada") ]; get "/shop" ~expect:[ status 200 ]);
  page |> goto "/shop" |> ignore;
  Hunt.Http.(get "/shop" ~expect:[ html_text "h1" "Shop" ])
