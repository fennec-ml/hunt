(* What the runtime needs from the system, from this library's own stubs rather than [Unix]: inline
   tests link into whatever their library links into, a browser bundle included, and there [Unix]'s
   start-up code would be paid for by everyone. Each stub has a JavaScript twin. *)

external now_ns : unit -> int = "hunt_now_ns" [@@noalloc]
external usage : unit -> int * int = "hunt_usage" (* nanoseconds of CPU, and how often it paused of its own accord *)
external runnable_ns : unit -> int = "hunt_runnable_ns" [@@noalloc]
external isatty_stdout : unit -> bool = "hunt_isatty_stdout"
external getpid : unit -> int = "hunt_getpid" [@@noalloc]
external getppid : unit -> int = "hunt_getppid" [@@noalloc]
external setenv : string -> string -> unit = "hunt_setenv"
external unsetenv : string -> unit = "hunt_unsetenv"
external lock_open : string -> int = "hunt_lock_open"
external lock_close : int -> unit = "hunt_lock_close"
external lock : int -> int -> int -> unit = "hunt_lock"
external divert : int -> string -> int = "hunt_divert" (* descriptor 1 or 2 into this file; what it was *)
external restore : int -> int -> unit = "hunt_restore"
external is_link : string -> bool = "hunt_is_link"
external real_path : string -> string = "hunt_real_path"
external custom_id : Obj.t -> string = "hunt_custom_id"

(* slots and workers *)
external cpus : unit -> int = "hunt_cpus"
external cpu_ticks : unit -> int * int * int = "hunt_cpu_ticks" (* idle, all, of how many CPUs *)
external throttled : unit -> int = "hunt_throttled"
external slot_take : int -> int -> bool = "hunt_slot_take"
external slot_give : int -> int -> unit = "hunt_slot_give"
external slot_free : int -> int -> bool = "hunt_slot_free"
external queue : int array -> int = "hunt_queue"
external queue_take : int -> int = "hunt_queue_take"
external queue_close : int -> unit = "hunt_queue_close"
external worker : string -> string array -> int -> int = "hunt_worker"
external wait : int -> int = "hunt_wait"

(* a test that does not end *)
external alarm_in : int -> unit = "hunt_alarm_in" [@@noalloc]
external alarm_test : mark:string -> name:string -> file:string -> line:int -> since:int -> unit = "hunt_alarm_test" [@@noalloc]
external alarm_here : unit -> bool = "hunt_alarm_here" [@@noalloc]
external alarm_over : unit -> unit = "hunt_alarm_over" [@@noalloc]
external alarm_heard : string -> unit = "hunt_alarm_heard" [@@noalloc]

(* the time of day, and how far it is moved (hunt_clock.c) *)
external real_ns : unit -> int = "hunt_real_ns"
external clock_move : int -> unit = "hunt_move_clock"
external clock_moved : unit -> int = "hunt_clock_moved_by"
external clock_can_move : unit -> bool = "hunt_clock_can_move"
