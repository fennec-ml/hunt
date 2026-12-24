# hunt

All the testing an OCaml project needs, in one package: from an assertion beside the code to a real browser, with one
setup, one command and one kind of report.

```ocaml
let%test "a code is six digits" = String.length (code ~seed:7) = 6

let%prop "decoding undoes encoding" = fun (s : string) -> decode (encode s) = s

let%http "a login lasts" = fun () ->
  submit "/login" [ ("name", "ada"); ("password", "right") ] ~expect:[ redirect_to "/home" ];
  get "/home" ~expect:[ status 200; html_text "h1" "Hello, ada" ]

let%browser "adding to the cart" = fun page ->
  page |> goto "/shop" |> click "text=Add to cart" |> expect_text ".cart .count" "1" |> ignore

let%system "the port is free again after a crash" = fun sb ->
  let port = free_port sb in
  let server = spawn sb [ "../bin/server.exe"; "--port"; string_of_int port ] in
  wait_ready server ~port ();
  signal server Sys.sigkill;
  wait_until (fun () -> not (port_open port))
```

A test that fails tells you why, without a message from you:

```
  FAIL  a new author can edit (0.1ms) (src/user.ml:41)
     false: List.mem "editor" user.roles
  FAIL  the total (0.0ms) (src/cart.ml:18)
     total cart + shipping = 1200
     left:  1150
     right: 1200
```

## Set up

```
opam install hunt
```

A library's own tests live in its source files:

```dune
; src/dune
(library
 (name shop)
 (inline_tests)
 (preprocess (pps hunt.ppx)))
```

Tests of the running program live in a folder of their own, with the same stanza:

```dune
; test/dune
(library
 (name shop_tests)
 (libraries hunt)
 (inline_tests (deps ../bin/server.exe))
 (preprocess (pps hunt.ppx)))
```

```ocaml
(* test/app.ml: how to start it, on a port hunt picks *)
let () = Hunt.app (Hunt.App.command (fun port -> [ "../bin/server.exe"; "--port"; string_of_int port ]))

(* test/login_test.ml *)
open Hunt.Http
let%http "the front page" = fun () -> get "/" ~expect:[ status 200; is_html ]
```

`dune test` runs everything. A release build (`dune build --profile release`) drops every test and every fixture, so nothing
of hunt ends up in what you ship.

## The kinds of test

| | what it is for |
|---|---|
| `let%test "…" = cond` | One condition. When false, it shows the part that was, and both sides of a comparison. |
| `let%test_unit "…" = expr` | Several checks, with `check` and `check_eq`. Fails when it raises. |
| `let%golden "…" = text` | Output kept in the source. `dune promote` writes it the first time, and accepts a change. |
| `let%prop "…" = fun (x : t) -> cond` | Something true of every value. The types choose the generator; a failure shows the smallest value. |
| `let%fixture x = …` | A value only tests use, dropped with them. |
| `{@ocaml[ … ]}` in a doc comment | An example that is also a test. |
| `let%http "…" = fun () -> …` | Requests, sessions, forms, JSON, pages by selector, event streams, WebSockets. `client` is another user, `load` asks many times at once. |
| `let%browser "…" = fun page -> …` | A real Chrome, no driver to install. Steps wait for what they need. |
| `let%system "…" = fun sb -> …` | Whole programs, what they read and write, their ports and signals, in a folder that is cleaned up. |
| `let%system_manual "…"` | The same, only with `--manual`. |

Take the first kind that can see the mistake: an inline test takes
microseconds, a request about a millisecond, a browser test about twenty.

All of them name the elements of a page the same way, as a person would: `button=Save`, `link=Orders`, `dialog=Cart` and every other
role with its name, `label=Email`, `text=Sign in`, `button^=Remove` for how it begins and `text*=total` for a part. Or CSS,
`li:has-text("Pears") button`, `li nth=-1`, and `dialog=Cart >> button=Pay` for one inside the other. An inline test asks the same of
HTML that a function returns: `Page.texts "li" (render cart) = [ "Pears"; "Plums" ]`.

Around them: `Hunt.Stub` stands in for the services your program calls (HTTP, WebSockets, mail), and `Hunt.Clock` is a clock the test
moves, for an hour of retries in no time.

A program whose data takes long to make has it made once: `Hunt.App.prepared` fills a folder, and each test file's instance gets
a copy, which costs next to nothing on a file system that shares content.

The program under test can live at another time, whatever it is written in. The pages it serves live there with it:

```ocaml
let year_end = Hunt.App.command ~at_time:"2026-12-31T23:59:30" (fun port -> …)

let () = Hunt.Http.suite "the login runs out" ~app:year_end (fun () ->
    submit "/login" [ … ];
    advance 3600.;
    get "/home" ~expect:[ redirect_to "/login" ])
```

A plain function gives an inline test its surroundings, and takes them back afterwards:

| | |
|---|---|
| `at_time "2026-12-31T23:59" f` | It is then, for whatever asks for the time of day; the clock goes on from there. |
| `with_env [ ("SHOP_URL", "…") ] f` | These environment variables. |
| `with_files [ ("a.txt", "…") ] f` | A folder of its own. |
| `printed (fun () -> …)` | What it wrote, C code and started programs included. |
| `raised (fun () -> …)` | The exception. |
| `allocated f < 20`, `median_ms f < 3.` | A limit on work. Both hold on a busy machine too, and on a slow one. |
| `lines_with "Printf.eprintf" (files ~ending:".ml" "../src") = []` | A rule about the source. |

## In the browser

The mouse and the keyboard are the browser's own, so a page gets the events a person would cause. What else a project tends to
write by hand is there:

| | |
|---|---|
| `remembered "ada" login` | Log in once; every other test starts from the result. |
| `another ~name:"bob" page` | A second user in the same test. |
| `intercept "https://js.stripe.com/*" answer` | Answer a request yourself, or refuse it. A path alone is the app's. |
| `at_time`, `advance 3600.` | Stop the page's clock, and let an hour of its timers pass at once. The cookies grow older with it. |
| `surroundings ~dark:true ~mobile:true ~offline:true ~locale:"de-DE" …` | Another visitor. |
| `passkeys` | A device that holds passkeys: it makes one and signs with it, and no window asks for a finger. |
| `unanswered (click "button=Pay" …)` | Hold back requests and socket messages, to see what a page shows until the answer comes. |
| `hold "button=Hold to send" (…)` | The mouse stays down during these steps. |
| `repeat (click …) ~until:(…)` | Again, until it works: a button that is there before its script. |
| `expect_fits` | Nothing sticks out sideways; a failure names what does. |
| `paste`, `read_clipboard`, `read_sent` | A clipboard for each page, and what went over its WebSockets. |
| `Browser.always (…)` | What every page of every test starts with. |
| `picture "cart-phone"` | A picture to look at, only with `--screenshots`. |
| `accept_dialogs`, `expect_dialog` | `confirm` and `prompt`. No dialog ever holds a test up. |
| `opened_by (click "text=Receipt")`, `downloaded_by (click "text=Export")` | The new tab, the file. |
| `expect_screenshot "home"` | A picture kept beside the test. |
| `Hunt.Http.(post "/api/orders" …)` | Requests to the same app, the quickest way to what a test needs before it starts. |
| `expect_no_errors` | Nothing was logged, thrown, or missing: scripts, styles, pictures. |

Every test starts from the same place, whatever the machine is set to: light colours, pages asked for in English, a window of 1280 by 800.
A page has no internet, so no test depends on it: answer such addresses with `intercept`. `shop.test` and any other name in `.test`
is this machine.

## What to expect from it

**It is fast.** Inline tests run by the hundred thousand a second, and a run that takes longer than a tenth of a second is shared
among processes. Each test file gets its own instance of your program, and as many files run at once as the machine has room
for, in all runners of a build together. A browser test of six steps takes about 20 ms, a click a little over one: tests take turns in warm browser
contexts, each in a new tab with nothing left of the one before.

**Slow unit tests fail.** An inline test has 50 ms of its own time, however loaded the machine is, and as much more on a slow
machine as that is slower. One that needs more says why in its name: `"inflates the index [budget 400ms: 9 MB of zlib]"`.
That is for you while you write it: on a CI machine no test is too slow.

**A test that does not end is told.** An inline test has 30 seconds, and 300 on a CI machine or in a program of its own, where it
may start servers and wait for processes. One with a budget has at least a hundred times that. Then it is stopped and fails with
the line it was at, and the others go on. One that waits in C, for a lock say, cannot be stopped from inside: it ends its process,
which says which test it was.

**Nothing leaks.** Programs a test starts end with it, and so does whatever they started. That holds for a run that is
interrupted too, or killed, as dune does in watch mode when the next change comes.

**Nothing sleeps.** Every wait has a condition and a limit, and says what it was waiting for when the limit is reached. Limits
are for a computer of today. Before hunt gives up it looks how fast this one is at the moment: a small board, an emulated CPU or
a container with a tenth of one has as much more time as it is slower, and the failure says so.

## Many libraries

dune links and starts a runner for each library with `(inline_tests)`. In a project of dozens of libraries that takes longer
than all the tests in them, on macOS above all, where the system checks every new program before its first start. One runner
can do it for all: leave `(inline_tests)` out of the libraries and name them in one place.

```dune
; test/all/dune, beside a main.ml of one line: let () = Hunt_unit.main ~libraries:true ()
(test
 (name main)
 (link_flags (-linkall))
 (libraries hunt.unit shop cart accounts))
```

40 libraries with 200 tests each, all depending on one of them (M5, `bench/scale.sh 40`):

| | a runner each | one runner | one, `(modes byte)` |
|---|---|---|---|
| everything, from nothing | 23 s | 11 s | 5 s |
| after an edit in the library all others use | 22 s | 8 s | 3 s |

Each test still runs in its library's folder; files it reads go into the runner's `(deps)`. A library may keep its
`(inline_tests)` and is then left to its own runner. That is the place for tests that need a process to themselves: ones that
call `Unix.fork`, which OCaml refuses once any test has started a domain, and those of a library that only exists as bytecode,
which dune leaves out of a native runner without a word. A library with inline tests that no runner runs is named at the end
of the run.

## Running

`dune test` prints failures in full and one line per library. For more, set a variable or run the test program with an option;
each failure prints the command that repeats it.

| | |
|---|---|
| `HUNT_GREP=text`, `--grep text` | Only tests whose name contains the text. |
| `HUNT_VERBOSE=1`, `--verbose` | Passing tests too. |
| `HUNT_UPDATE=1` | Accept goldens in files, and screenshots. |
| `HUNT_SEED=7`, `HUNT_COUNT=10000` | Other values, and more of them, for properties. |
| `HUNT_NOW=2027-03-01` | Run on another day, your program and its pages too, to find the test that only passes this year. |
| `HUNT_TZ=Europe/Berlin` | Run in another time zone. Otherwise it is UTC, whatever the machine is set to. |
| `HUNT_REPORT=dir` | A JUnit file and a JSON-lines file for each runner. |
| `HUNT_SCREENSHOTS=dir`, `--screenshots dir` | A picture of each page a browser test failed on, and those a test takes with `picture`. |
| `HUNT_URL=https://…` | Test this address and start nothing. |
| `HUNT_INTERNET=1` | Browser tests may reach the internet. |
| `HUNT_KEEP_FAILED=1` | Keep the folder of a system test that failed. |
| `HUNT_BUDGET_MS=100` | Another time budget for inline tests, which counts on a CI machine too. |
| `HUNT_LIMIT_S=5` | Another limit for an inline test that does not end, instead of the 30 or 300 s; `0` for none, in a debugger say. |
| `HUNT_SLOWNESS=5` | Budgets and limits five times as long, instead of as this machine is slower: for a program that was built to be slow. |
| `CHROME=/path` | The browser to use. |

`dune` passes no options on, and does not run again what already passed: `HUNT_COUNT=10000 dune test --force`.

## Requirements

OCaml 5.2 or later, dune 3.17 or later, Linux or macOS. Browser tests need Chrome, Chromium or Edge; `Hunt.Browser.optional ()`
skips them where there is none.

A library with inline tests links only `hunt.unit`, which has no dependencies, not even `unix`, and works under js_of_ocaml.
Eio, TLS and the rest come in with `(libraries hunt)`.

## More

The [API documentation](https://ocaml.org/p/hunt/latest/doc) starts at `Hunt`. The tests of [test/live](test/live) use every kind
against a small site. hunt grew inside [Fennec](https://github.com/fennec-ml/fennec), which tests everything with it; it knows
nothing of Fennec and works with any server. MIT licensed.
