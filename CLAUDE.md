# hunt

One package for every kind of test. `lib/unit` is the runtime of inline tests, `lib/prop` properties, `lib/ppx` the `let%…`
forms, `lib` the kinds that need a running program.

```sh
dune build @default @runtest   # everything; green before every commit
bench/scale.sh                 # what hunt costs a project of many libraries
bench/running.sh               # what it costs to test a running program, over HTTP and in a browser
bench/others.sh                # the README's numbers beside ppx_expect, alcotest and others; others_browser.sh: beside Playwright
```

Compare a benchmark only with another run on the same machine, a moment before or after.

- A unit test stands beside the function that it tests, here as everywhere. In `lib/unit` hunt cannot run them, since its ppx needs that library:
  `lib/untested` leaves them out, and `test/itself` compiles the same files with them. A golden there is accepted with
  `HUNT_UPDATE=1 dune build @test/itself/runtest`. `test/` is for what needs a program, a browser, or a fake one.
- `hunt.unit` has no dependencies and no Unix: it links into whatever a library links into, browser bundles included. What it
  needs from the system is a C stub with a JavaScript twin.
- The library `hunt` joins the runner of `hunt.unit` through `Hunt_unit.beyond`. There is one runner, one command line, one
  report.
- A scenario kind registers with `Scenario.add` and reports through `Reporter`. It does not print and does not exit.
- What runs in the page is `lib/page.js`; `cdp_backend.ml` only calls it. `test/driver` tests the steps over a fake page.
- `lib/unit/selector.ml` and the finder in `page.js` read one language. What one learns, the other learns, with a test in
  `test/live` for each.
- The clock in `lib/unit/hunt_clock.c` is built twice: into every test program, and as a library that hunt carries and loads
  into the programs it starts. A test may move the time of day, so measure with `Moment.passed`.
- What must be gone when the runner is, even one that is killed, goes through `lib/leftovers.ml`.
- Whatever a runner does beside its first thing takes a slot (`lib/unit/slots.ml`): dune runs many runners at once.
- Every wait has a condition and a limit. No sleeps, no fixed ports, no shell command lines. The limit goes through
  `lib/limit.ml`, which gives a slow machine more time: do not compare with a clock yourself.
- A test supposes no speed of the machine and no order of two things that run side by side. What a golden says of a slow
  machine is set with `HUNT_SLOWNESS`.
- A failure must be enough to fix the mistake without running it again. `test/output` is a golden of every failure's text.
- Every public module has an `.mli` with an example in it. One concept per file.
