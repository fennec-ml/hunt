(* Nothing can stop these from inside. *)

(* a lock that another domain has and keeps *)
let for_a_lock () =
  let lock = Mutex.create () and taken = Atomic.make false in
  let _ : unit Domain.t =
    Domain.spawn (fun () ->
        ignore (Unix.sigprocmask SIG_BLOCK [ Sys.sigalrm ] : int list);
        Mutex.lock lock;
        Atomic.set taken true;
        ignore (Unix.select [] [] [] (-1.) : _ * _ * _))
  in
  while not (Atomic.get taken) do Domain.cpu_relax () done;
  Mutex.lock lock

let rec whatever_comes () = match Unix.sleepf 1. with () | (exception _) -> whatever_comes ()

let%test "one that ends" = true
let%test_unit "it waits for a lock" = for_a_lock ()
let%test_unit "it catches whatever comes, and goes on" = whatever_comes ()
let%test "one that nobody hears of" = false
let () = Hunt_unit.main ()
