(** Where this process sits in a dune workspace, and the files around it. *)

(** The build folder ([…/_build]), when dune runs this process. *)
val root : unit -> string option

(** The workspace folder above it. *)
val workspace : unit -> string option

(** The folder in the source tree that this process's build folder mirrors (else the current one). *)
val source_dir : unit -> string

(** This process's build folder from the workspace, as it is outside a sandbox: [_build/default/test]. *)
val kept_dir : unit -> string option

(** A path given relative to {!source_dir}. *)
val in_source_dir : string -> string

(** The copy of a source file (named from the workspace root, as the compiler does) next to this process. *)
val find_source : string -> string option

type library = { folder : string;  (** from the workspace, where its dune file is *) own_runner : bool  (** it says [(inline_tests)] *) }

(** The library a source file belongs to. *)
val library_of : workspace:string -> string -> library

val has_own_runner : string -> bool

(** Go to the folder dune runs that library's tests in, so that the files they read are found. *)
val enter_library : string -> unit

(** Write a file whole, creating its folders. *)
val write : string -> string -> unit

val read : string -> string
