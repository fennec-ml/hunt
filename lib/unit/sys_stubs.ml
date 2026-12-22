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
external divert_stdout : string -> int = "hunt_divert_stdout"
external restore_stdout : int -> unit = "hunt_restore_stdout"
external is_link : string -> bool = "hunt_is_link"
external custom_id : Obj.t -> string = "hunt_custom_id"

(* slots and workers *)
external cpus : unit -> int = "hunt_cpus"
external cpu_ticks : unit -> int * int = "hunt_cpu_ticks"
external slot_take : int -> int -> bool = "hunt_slot_take"
external slot_give : int -> int -> unit = "hunt_slot_give"
external slot_free : int -> int -> bool = "hunt_slot_free"
external queue : int array -> int = "hunt_queue"
external queue_take : int -> int = "hunt_queue_take"
external queue_close : int -> unit = "hunt_queue_close"
external worker : string -> string array -> int -> int = "hunt_worker"
external wait : int -> int = "hunt_wait"
