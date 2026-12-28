# Unreleased

- In bytecode an inline test has twenty times its budget. Arithmetic takes that much longer there, so tests failed in `fennec dev` or a plain
  `dune test` that are fast in native code.
- `--only-file` can be there several times. For who runs inline tests by hand, `Hunt_unit.Cli.t` has `only_files`, a list, where it had one.
- `Http.submit` says which page the form is on, in the `Referer`, as a browser does. Its `~action` may leave out what follows the `?`, so a test
  presses "delete" without knowing the id in that form's address. A form or a redirect that goes to `?page=2` stays at its path, where the last
  part of that was lost.
- hunt can stay with you: `hunt.ppx` is a backend for dune's `instrumentation`, so a package has its tests beside its code, and whoever installs
  it gets neither the tests nor hunt. The page `packages` of the documentation has the few lines that it takes.
- The release of an app that lists `hunt.ppx` has nothing of hunt at all. Its tests were gone, but it still asked hunt's clock for the time, which
  on Linux takes a call of the system each time. That clock is `hunt.clock` now, which each runner of inline tests links by itself. A program of
  your own that runs inline tests names it beside `hunt.unit`, if a test in it uses `at_time`.
- `type%fixture`, `exception%fixture` and `module%fixture` are for what only tests use, as `let%fixture` is, and leave a release build with
  them.
- QCheck 0.90 or later: `Hunt_prop.Gen` has the names it came with, `oneof_list` and others.
- `let%prop` needs nothing beside `hunt.ppx` where that is an instrumentation. An app that lists it in its `(pps ...)` names `hunt.prop` as well,
  as before: what the ppx brings along by itself is part of its release and of its pages.
- A failure in a file that dune's `copy_files#` copied quotes the right line, and `HUNT_UPDATE=1` puts a golden where it belongs. Both were one line
  off, and the source was damaged.
- The tests of hunt.unit stand in hunt.unit, beside what they test.
- The README says what hunt is for and how fast it is beside others. Its tables are pages of the documentation now, `toolbox` and `running`.
- `Browser.passkeys` gives a page a device that holds passkeys, so signing in with one can be tested like anything else.
- An inline test that does not end is stopped after 30 seconds, on a CI machine or in a program of its own after 300, and one with a
  budget not before a hundred times that. It fails with the line it was at, a property with the value it was trying, and the others go
  on. The whole run stood still for ever, and nobody heard in which test. One that waits in C, for a lock say, cannot be stopped from
  inside: it ends its process, which says which test it was. One timer does for all tests, and only goes off for one that is over its
  limit. `HUNT_LIMIT_S=5` gives another limit, `0` none.
- When a run of many inline tests is killed, the other processes that it had started for them stop, too. They did all that was left.
- A program that puts itself into a session of its own outlives the test that started it. While it still wrote into the test's folder,
  this could not be removed: the whole run ended with `Unix.ENOTEMPTY`, and nobody heard how the test went. The folder goes at the end
  of the run now.
- `Websocket.receive`, `eventually` and all else that waits lets others go on in an event loop that hunt has not started, too. It slept
  there for the whole process, so that a server in the same one could not answer.
- A program that removes its own files as it ends, while hunt removes the test's folder, no longer ends the run with `Unix.ENOENT`.
- js_of_ocaml has nothing to say about `hunt.unit` any more. It warned of a number there, in the first build of every project that has a
  library with inline tests in a browser's bundle.

# 0.1.3 (2026-12-23)

- The time budget of an inline test no longer counts on a CI machine (`CI` is set there) nor while opam builds a package. It is for whoever
  writes the test, and a machine that builds for many says nothing of how fast one is. `HUNT_BUDGET_MS=50` brings it back.
- A slow machine has more time everywhere, not only for the budget of an inline test: every limit is as much longer as the machine
  is slower. That goes for a request, a step in the browser, a wait in a system test, the start of the app and a whole test, for
  `max_elapsed` and for `Load.expect`. hunt looks before it gives up, so it also holds for a machine that became slow meanwhile, or a
  container that has little of a CPU. The failure says how slow the machine was. The time in which all stands still, a laptop asleep or a
  container on hold, does not count.
- `HUNT_SLOWNESS=5` takes the machine for five times slower instead of measuring it. hunt's own tests no longer depend on how fast the
  machine is.
- A program that a test starts can be ended from its first moment. A runner that was killed just then left it behind, and in a container
  with an emulated CPU (qemu) a test that ended one right after its start stood still for ever. There a program that does not exist is
  noticed now, too. And a program that cannot be ended, for it runs as another user, no longer holds up all other tests: hunt says so.
- On macOS a program that was just being started when its parent was killed lived on. hunt kills until nobody is left, and it also removes
  what a dying program still writes into its folder.
- On macOS a second page (`another`), or the page of a test that failed, ran on after its test, and a minute later Chrome ended because of
  it: a run that took longer lost all browser tests from there on. A page ends with its test now.
- More text than a pipe holds, sent to a program that does not read it, stopped the whole run. The others go on now, and after 30 seconds
  the test fails and says so.
- An inline test over its budget runs once more, and only the time of that run counts now. One that can hold only once, or that builds on
  those before it, failed there for a reason of its own.
- A click, or a button that is held, fails when the element moved away from the mouse every time. It passed when the time was over.
- No port is given to two tests, nor one that another program could not take yet.
- dune's build folder may be behind a link, as `--build-dir /tmp/…` is on macOS: tests did not find their files there, nor goldens theirs.
- A container has the CPUs of its quota, not those of its host, and no test is over its budget because the quota was used up. An
  inline test that sleeps too long is over it on a machine with a single CPU too.

# 0.1.2 (2026-12-23)

- A slow machine, a small board or an emulated one, gives a test as much more time as it is slower. `median_ms` measures as on a
  computer of today, so that a limit in a test holds everywhere.
- `localhost`, and names that end in `.localhost` or `.test`, are this machine without asking a resolver: a jail or a container
  may have none.
- dune's build folder can have any name and lie anywhere (`--build-dir`).

# 0.1.1 (2026-12-23)

- A port that another program takes before the app has it is no failure: the app starts again on another one. Ports come from
  where the system gives none to connections.
- Tests that need a port or a terminal are skipped while opam builds a package on macOS, whose sandbox has neither.
- FreeBSD, and machines that store numbers with the highest byte first.

# 0.1.0 (2026-12-22)

First release as a package of its own. hunt was the testing library inside Fennec.

Compared with that library:

- Names: `hunt`, `hunt.ppx`.
- A failed condition shows what it was given. Properties come from type definitions.
- Elements by role and name, in the browser, in HTTP tests and in HTML that a function returns.
- HTTP: several clients, event streams, WebSockets, forms as a browser sends them.
- Browser: real mouse and keyboard, dialogs, tabs, downloads, a clipboard for each page, remembered logins, answered and held-back
  requests, pictures. Pages have no internet.
- Another time of day for a test, a program with its pages, or a whole run.
- `Browser.optional`: browser tests are skipped on a machine without Chrome, for packages that opam tests.
- Terminals and input in system tests. An app's data prepared once and copied for each test file.
- Test files side by side in every kind, and nothing left behind by a run that is killed.
