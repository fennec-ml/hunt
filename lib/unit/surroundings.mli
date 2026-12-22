(** What a test has around it: files of its own, what it prints. *)

(** [with_files [ ("app/config.json", "{}") ] (fun dir -> ...)] runs with a new folder that holds these files, and removes it
    and all that was added. [with_files []] is an empty folder. *)
val with_files : (string * string) list -> (string -> 'a) -> 'a

(** What the function wrote to standard output, by [print_string], [Printf] or [Format], by C code or a program it ran; with
    [errors] also what it wrote to standard error. For the output of a command:
    {[ let%golden "the usage" = printed (fun () -> Cli.usage ()) ]} *)
val printed : ?errors:bool -> (unit -> unit) -> string

(** With these environment variables, and afterwards those of before; [""] is none.
    [with_env [ ("SHOP_URL", "https://shop.example"); ("DEBUG", "") ] (fun () -> Config.read ())] *)
val with_env : (string * string) list -> (unit -> 'a) -> 'a

(** For a rule about the source itself. Every file in the folder and below, by its path; fails if there is none, for then the
    rule would hold of nothing.
    {[
      let%test "one place reads the clock" = lines_with "Unix.gettimeofday" (files ~ending:".ml" "../src") = [ "../src/now.ml:3: ..." ]
      let%test "no debugging left" = lines_with "Printf.eprintf" (files ~ending:".ml" "../src") = []
    ]} *)
val files : ?ending:string -> string -> string list

(** Each line of these files that contains the text, as [path:line: the line]. *)
val lines_with : string -> string list -> string list
