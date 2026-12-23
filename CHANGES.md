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
