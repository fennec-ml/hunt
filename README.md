<img src="https://raw.githubusercontent.com/fennec-ml/hunt/main/.github/scene.png" alt="hunt. Every kind of test. No waiting. A fennec leaps at a beetle in the sand.">

**A fennec hears a beetle under the sand, and lands on it in one leap.** hunt does that with bugs. One package tests everything an OCaml project has, from a single
function to a click in a real browser, so fast that you run it after every change.

- **One tool for all of it.** Inline tests, properties, golden files, HTTP, browser and whole programs: one setup, one command, one kind of report.
- **Faster than what you know.** Browser tests take less than half the time of Playwright. Thousands of unit tests in dozens of libraries are done two seconds after an edit.
- **It tells you why.** A failed test shows both sides, the line, and every step that led there, without a message from you.
- **For any server.** HTTP, browser and system tests start your program themselves, whatever language it is written in.
- **Free in production.** A release build drops every test, so they live right beside the code they check.

```ocaml
let%test "a code is six digits" = String.length (code ~seed:7) = 6

let%prop "decoding undoes encoding" = fun (s : string) -> decode (encode s) = s

let%http "a login lasts" = fun () ->
  submit "/login" [ ("name", "ada"); ("password", "right") ] ~expect:[ redirect_to "/home" ];
  get "/home" ~expect:[ status 200; html_text "h1" "Hello, ada" ]

let%browser "adding to the cart" = fun page ->
  page |> goto "/shop" |> click "button=Add to cart" |> expect_text ".cart .count" "1" |> ignore

let%system "the port is free again after a crash" = fun sb ->
  let port = free_port sb in
  let server = spawn sb [ "../bin/server.exe"; "--port"; string_of_int port ] in
  wait_ready server ~port ();
  signal server Sys.sigkill;
  wait_until (fun () -> not (port_open port))
```

When one fails, you know what to fix:

```
  FAIL  a new author can edit (0.1ms) (src/user.ml:41)
     false: List.mem "editor" user.roles
  FAIL  the total (0.0ms) (src/cart.ml:18)
     total cart + shipping = 1200
     left:  1150
     right: 1200
```

## Start

```
opam install hunt
```

**Beside the code.** A few lines in a library's `dune`, and its source files can hold their own tests:

```dune
(library
 (name shop)
 (libraries hunt.prop) ; for let%prop
 (inline_tests)
 (preprocess (pps hunt.ppx)))
```

```ocaml
(* src/shop.ml *)
let total prices = List.fold_left ( + ) 0 prices

let%test "an empty cart costs nothing" = total [] = 0
let%prop "the order does not matter" = fun (prices : int list) -> total prices = total (List.rev prices)
```

A release build drops them all. If others install your library, [a few lines more](https://ocaml.org/p/hunt/latest/doc/packages.html) keep hunt out of their way
altogether.

**Against the running program.** The same lines in a folder of its own, and how to start it. hunt picks a free port, waits until it answers, and gives each test file an
instance for itself:

```dune
; test/dune
(library
 (name shop_tests)
 (libraries hunt)
 (inline_tests (deps ../bin/server.exe))
 (preprocess (pps hunt.ppx)))
```

```ocaml
(* test/app.ml *)
let () = Hunt.app (Hunt.App.command (fun port -> [ "../bin/server.exe"; "--port"; string_of_int port ]))

(* test/login_test.ml *)
open Hunt.Http
let%http "the front page" = fun () -> get "/" ~expect:[ status 200; is_html ]
```

`dune test` runs everything. A server in another language is one line away: `[ "python3"; "-m"; "http.server"; string_of_int port ]`.

## The ladder

Take the first kind that can see the mistake.

| | finds | takes |
|---|---|--:|
| `let%test` `let%test_unit` | what one function gets wrong | microseconds |
| `let%golden` | what changed in an output, accepted with `dune promote` | microseconds |
| `let%prop` | the case nobody thought of, cut down to the smallest value that breaks it | about a millisecond |
| `{@ocaml[ … ]}` in a doc comment | an example that no longer works | microseconds |
| `let%http` | a wrong redirect, cookie, header, form or page | a millisecond |
| `let%browser` | what only a person with a mouse would notice, in a real Chrome and without a driver to install | 20 milliseconds |
| `let%system` | how a program starts, crashes, writes its files and holds its ports | as long as it does |

## What you no longer build yourself

- **Time.** Move the clock of a test, of your server or of a page: `advance 3600.`, and the login has run out. An hour of retries takes no time.
- **The outside world.** `Hunt.Stub` answers in the place of Stripe, a mail server or a websocket. `intercept` does it inside the page.
- **People.** Log in once and start every test from there. A second visitor in the same test, a phone, a dark screen, a device offline, a passkey.
- **Elements by what they say.** `button=Save`, `label=Email`, `dialog=Cart >> button=Pay`, or CSS. Steps wait for what they need.
- **Data that takes long to make** is made once, and each test file gets its own copy.
- **Limits that hold.** `allocated f < 20` and `median_ms f < 3.` give the same answer on a busy laptop and on a small server.
- **Load.** `load` asks many times at once, and says how long it took.

[The toolbox](https://ocaml.org/p/hunt/latest/doc/toolbox.html) shows all of it.

## How fast

**In the browser.** 144 tests of six steps in 24 files, each file with its own server:

| | |
|---|--:|
| **hunt** | **3.7 s** |
| Playwright, as it comes | 8.1 s |
| Playwright, one worker | 14.1 s |

**Beside the code.** 4,800 tests in 24 libraries, built and run after an edit in the library that all others use:

| | |
|---|--:|
| **hunt, one runner for all** | **1.5 s** |
| alcotest | 6.8 s |
| hunt, a runner for each library | 7.9 s |
| ppx_inline_test | 8.0 s |
| ppx_expect | 12.0 s |

Most of that time is dune linking and macOS checking new programs, which is why [one runner](https://ocaml.org/p/hunt/latest/doc/running.html) makes such a difference. The tests
themselves run by the hundred thousand a second. All of it was measured on an Apple M5; `bench/others.sh` and `bench/others_browser.sh` measure yours.

## You can trust it

- **Nothing leaks.** What a test starts ends with it, even when the run is killed.
- **Nothing sleeps.** Every wait has a condition and a limit, and says what it was waiting for.
- **Nothing hangs.** A test that does not end is stopped, named with the line it was at, and the others go on.
- **Nothing depends on the machine.** Tests run in UTC, in a window of the same size, without the internet, and a slower computer gets as much more time as it is slower.
- **Slow unit tests fail.** 50 ms is the budget, so a suite that is fast today is fast in two years.

## Read on

- [The documentation](https://ocaml.org/p/hunt/latest/doc), with an example for nearly everything.
- [Running tests](https://ocaml.org/p/hunt/latest/doc/running.html): filters, seeds, other time zones, reports for CI.
- [test/live](test/live) uses every kind against a small site.

OCaml 5.2 or later, on Linux and macOS. Browser tests use the Chrome, Chromium or Edge that is there. What a library with inline tests links has no dependencies, and runs under
js_of_ocaml too.

## The family

A fennec is the fox of the desert, where OCaml lives. [Fennec](https://github.com/Anonyfox/fennec) is the web framework, and its parts stand on their own feet:
**hunt** finds the bugs, [**burrow**](https://github.com/fennec-ml/burrow) keeps the data safe, [**paw**](https://github.com/fennec-ml/paw) touches the network.

MIT licensed. Made by [Fox](https://anonyfox.com).
