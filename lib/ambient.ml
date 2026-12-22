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

let sleep s = match !current with Some env -> Eio.Time.sleep (Eio.Stdenv.clock env) s | None -> Unix.sleepf s

let rec until ~deadline ~interval f =
  match f () with
  | v -> v
  | exception (Eio.Cancel.Cancelled _ as e) -> raise e
  | exception e ->
    if Hunt_unit.Moment.passed () >= deadline then raise e;
    sleep interval;
    until ~deadline ~interval f

let eventually ?(within = 5.) ?(interval = 0.05) f =
  try until ~deadline:(Hunt_unit.Moment.passed () +. within) ~interval f
  with (Failure _ | Hunt_unit.Check_failed _) as e ->
    failwith (Printf.sprintf "still not so after %.1f s: %s" within (Hunt_unit.describe e))

let free_port () =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  match Unix.getsockname fd with Unix.ADDR_INET (_, p) -> p | Unix.ADDR_UNIX _ -> assert false

let port_open port =
  let fd = Unix.socket ~cloexec:true Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  match Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port)) with () -> true | exception Unix.Unix_error _ -> false

let%test "eventually returns once it holds" =
  let tries = ref 0 in
  eventually ~interval:0. (fun () -> incr tries; if !tries < 3 then failwith "not yet" else !tries) = 3

let%test "eventually gives up with the last reason" =
  match eventually ~within:0. (fun () -> failwith "no mail") with () -> false | exception Failure m -> Hunt_unit.contains m "no mail"
