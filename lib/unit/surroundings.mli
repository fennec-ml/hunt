(** What a test has around it: files of its own, what it prints. *)

(** [with_files [ ("app/config.json", "{}") ] (fun dir -> ...)] runs with a new folder that holds these files, and removes it
    and all that was added. [with_files []] is an empty folder. *)
val with_files : (string * string) list -> (string -> 'a) -> 'a

(** [printed f] is what [f ()] wrote to standard output: by [print_string], [Printf] or [Format], by C code or a program it
    ran. For a golden of a command's output:
    {[ let%golden "the usage" = printed (fun () -> Cli.usage ()) ]} *)
val printed : (unit -> unit) -> string
