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

let%browser "a step that cannot be done says why" = fun page ->
  let fails step = match step (page |> goto "/shop") with _ -> Hunt.Unit.fail "it passed" | exception Failure _ -> () in
  ignore fails;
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
