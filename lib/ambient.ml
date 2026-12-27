let current : Eio_unix.Stdenv.base option ref = ref None

let run f =
  match !current with
  | Some env -> f env
  | None ->
    Eio_main.run (fun env ->
        current := Some env;
        Fun.protect ~finally:(fun () -> current := None) (fun () -> f env))

let within env f =
  let before = !current in
  current := Some env;
  Fun.protect ~finally:(fun () -> current := before) f

(* Also in a loop that somebody else has started without a word: who sleeps there for all of them waits for what cannot come. *)
let is_in_a_loop () = match Eio.Fiber.check () with () -> true | exception Effect.Unhandled _ -> false | exception Eio.Cancel.Cancelled _ -> true

let sleep s = if is_in_a_loop () then Eio_unix.sleep s else Unix.sleepf s
let yield () = if is_in_a_loop () then Eio.Fiber.yield ()
let protect f = if is_in_a_loop () then Eio.Cancel.protect f else f ()

let%test "whoever waits in a loop of their own lets the others in it go on [budget 1s: it starts one]" =
  let other = ref false and seen = ref false in
  Eio_main.run (fun _ -> Eio.Fiber.both (fun () -> sleep 0.001; seen := !other) (fun () -> other := true));
  sleep 0.;
  yield ();
  protect (fun () -> !seen)

(* On macOS, opam builds packages where no port and no terminal can be opened. Anywhere else that is a failure. *)
let unless_opam_forbids f =
  try f () with
  | Unix.Unix_error (Unix.EPERM, ("bind" | "terminal"), _) when Sys.getenv_opt "OPAM_PACKAGE_NAME" <> None ->
    Hunt_unit.skip "opam does not let a package open ports and terminals on this system"

(* without SO_REUSEADDR, for a program may do without it too: then a port whose last connections ended a moment ago is not free *)
let is_free port =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  match unless_opam_forbids (fun () -> Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))) with
  | () -> true
  | exception Unix.Unix_error (Unix.(EADDRINUSE | EACCES), _, _) -> false

(* Below the ports that systems give to connections, from 32768 on: one of those could be taken again before the program that
   this one is for has it. *)
let ports = lazy (Random.State.make_self_init ()) (* each fork of a program has its own *)

let free_port () =
  let rec go tries =
    let port = 20_000 + Random.State.int (Lazy.force ports) 12_000 in
    if (tries = 0 || Hunt_unit.Slots.port port) && is_free port then port else go (max 0 (tries - 1))
  in
  go 100

let rec port_open port =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  match Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port))) with
  | () -> true
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> port_open port (* the end of a program is no answer *)
  | exception Unix.Unix_error _ -> false
