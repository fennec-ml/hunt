external spawn : string array -> string array -> string -> int * int * string * string -> (int -> unit) -> int = "hunt_spawn"

let programs : (int, unit) Hashtbl.t = Hashtbl.create 8
let files : (string, unit) Hashtbl.t = Hashtbl.create 8

let rec delete p =
  match (Unix.lstat p).st_kind with
  | S_DIR -> Array.iter (fun f -> delete (Filename.concat p f)) (Sys.readdir p); Unix.rmdir p
  | _ -> Unix.unlink p
  | exception Unix.Unix_error (ENOENT, _, _) -> ()

(* It reads +pid and +/path for what there is, -… for what is gone again. The end of its input is the end of the runner. *)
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
for x in $all; do case $x in /*) ;; *) kill -9 -"$x" ;; esac; done
for x in $all; do case $x in /*) rm -rf "$x" || { sleep 1; rm -rf "$x"; } ;; esac; done|}

let clean () =
  Hashtbl.iter (fun pid () -> try Unix.kill (-pid) Sys.sigkill with Unix.Unix_error _ -> ()) programs;
  Hashtbl.iter (fun file () -> try delete file with Unix.Unix_error _ | Sys_error _ -> ()) files

(* the way to the shell, there from the first thing to look after *)
let shell =
  lazy
    (let input, output = Unix.pipe ~cloexec:true () in
     let number : Unix.file_descr -> int = Obj.magic (* a descriptor is one, on Unix *) in
     let pid = spawn [| "/bin/sh"; "sh"; "-c"; script |] [| "PATH=/usr/bin:/bin" |] "/" (number input, -1, "/dev/null", "") ignore in
     Unix.close input;
     let us = Unix.getpid () in
     at_exit (fun () ->
         (* not in a fork of a test's *)
         if Unix.getpid () = us then begin
           clean ();
           try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ()
         end);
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
