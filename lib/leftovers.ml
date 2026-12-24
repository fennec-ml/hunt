external spawn : string array -> string array -> string -> int * int * string * string -> (int -> unit) -> int = "hunt_spawn"
external end_group : int -> bool = "hunt_end_group"

let programs : (int, unit) Hashtbl.t = Hashtbl.create 8
let files : (string, unit) Hashtbl.t = Hashtbl.create 8

let rec delete p =
  match (Unix.lstat p).st_kind with
  | S_DIR -> Array.iter (fun f -> delete (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p
  | _ -> Unix.unlink p
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

(* It reads +pid and +/path for what there is, -… for what is gone again. The end of its input is the end of the runner. It kills until
   nobody is left, as hunt_end_group does: where there is /proc, once is enough. *)
let script =
  {|nl='
'
IFS=$nl; set -f; all=
while read -r l; do
  x=${l#?}
  case $l in
    +*) all=$all$x$nl ;;
    -*) rest=; for y in $all; do [ "$y" = "$x" ] || rest=$rest$y$nl; done; all=$rest ;;
  esac
done
for x in $all; do case $x in /*) ;; *) n=0; while kill -9 -"$x" && [ ! -d /proc/self ] && [ $n != 100 ]; do n=$((n+1)); sleep 0.1; done ;; esac; done
for x in $all; do case $x in /*) n=0; until rm -rf "$x" || [ $n = 30 ]; do n=$((n+1)); sleep 1; done ;; esac; done|}

(* whether that was all: a program may still be writing as it dies, or start another *)
let clean () =
  let ended = Hashtbl.fold (fun pid () all -> end_group pid && all) programs true in
  Hashtbl.fold (fun file () all -> match delete file with () -> all | exception (Unix.Unix_error _ | Sys_error _) -> false) files ended

(* the way to the shell, there from the first thing to look after *)
let shell =
  lazy
    (let input, output = Unix.pipe ~cloexec:true () in
     let number : Unix.file_descr -> int = Obj.magic (* a descriptor is one, on Unix *) in
     let pid = spawn [| "/bin/sh"; "sh"; "-c"; script |] [| "PATH=/usr/bin:/bin" |] "/" (number input, -1, "/dev/null", "") ignore in
     Unix.close input;
     let us = Unix.getpid () in
     at_exit (fun () ->
         (* not in a fork of a test's; and what could not be cleaned away is left to the shell *)
         if Unix.getpid () = us && clean () then try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
     let stop code = Sys.Signal_handle (fun _ -> exit code) in
     Sys.set_signal Sys.sigint (stop 130);
     Sys.set_signal Sys.sigterm (stop 143);
     Sys.set_signal Sys.sigpipe Signal_ignore;
     output)

let tell what = let line = what ^ "\n" in try ignore (Unix.write_substring (Lazy.force shell) line 0 (String.length line)) with Unix.Unix_error _ -> ()
let started pid = Hashtbl.replace programs pid (); tell ("+" ^ string_of_int pid)
let ended pid = if Hashtbl.mem programs pid then (Hashtbl.remove programs pid; tell ("-" ^ string_of_int pid))
let ours path = Hashtbl.replace files path (); tell ("+" ^ path); path
let file name ~suffix = ours (Filename.temp_file ("hunt-" ^ name ^ "-") suffix)
let folder ?within name = ours (Filename.temp_dir ?temp_dir:within ("hunt-" ^ name ^ "-") "")
let keep path = if Hashtbl.mem files path then (Hashtbl.remove files path; tell ("-" ^ path))
let remove path = delete path; keep path
let discard path = try remove path with Unix.Unix_error _ | Sys_error _ -> ()
