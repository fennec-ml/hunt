(* What the runtime needs from the system, from this library's own stubs rather than [Unix]: inline
   tests link into whatever their library links into, a browser bundle included, and there [Unix]'s
   start-up code would be paid for by everyone. Each stub has a JavaScript twin. *)

external now_ns : unit -> int = "hunt_now_ns" [@@noalloc]
external cpu_ns : unit -> int = "hunt_cpu_ns" [@@noalloc]
external runnable_ns : unit -> int = "hunt_runnable_ns" [@@noalloc]
external isatty_stdout : unit -> bool = "hunt_isatty_stdout"
external getpid : unit -> int = "hunt_getpid" [@@noalloc]
external setenv : string -> string -> unit = "hunt_setenv"
external lock_open : string -> int = "hunt_lock_open"
external lock_close : int -> unit = "hunt_lock_close"
external lock : int -> int -> int -> unit = "hunt_lock"
external custom_id : Obj.t -> string = "hunt_custom_id"
