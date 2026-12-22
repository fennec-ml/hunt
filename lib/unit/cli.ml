type t = {
  grep : string option;
  only_file : string option;
  list : bool;
  verbose : bool;
  bail : bool;
  manual : bool;
  jobs : int option;
  retries : int;
  timeout : float option;
  headed : bool;
  browsers : int;
  screenshots : string option;
}

let default =
  { grep = Env.get "HUNT_GREP"; only_file = None; list = false; verbose = Env.on "HUNT_VERBOSE"; bail = false; manual = false; jobs = None;
    retries = 0; timeout = None; headed = false; browsers = 1; screenshots = Env.get "HUNT_SCREENSHOTS" }

let usage =
  "options:\n\
  \  --grep TEXT        only tests whose name contains TEXT (HUNT_GREP)\n\
  \  --only-file FILE   only tests from this source file\n\
  \  --list             print the tests, run none\n\
  \  --verbose          print passing tests too (HUNT_VERBOSE=1)\n\
  \  --bail             stop at the first failure\n\
  \  --manual           include the tests marked manual\n\
  \  --jobs N           run up to N tests against a program at a time\n\
  \  --retries N        give a failing browser test N more tries\n\
  \  --timeout S        seconds a browser step may wait (default 5)\n\
  \  --headed           show the browser\n\
  \  --browsers N       browser processes to share the tests between\n\
  \  --screenshots DIR  a picture of each failing page (HUNT_SCREENSHOTS)\n\
  \  --color, --no-color, --ascii\n"

let parse args =
  let int flag v k = match int_of_string_opt v with Some n when n >= 0 -> k n | _ -> Error (Printf.sprintf "%s wants a number, not %S" flag v) in
  let caps f = Term.set (f (Term.caps ())) in
  let rec go o = function
    | [] -> Ok o
    | "--grep" :: v :: r -> go { o with grep = Some v } r
    | "--only-file" :: v :: r -> go { o with only_file = Some v } r
    | "--list" :: r -> go { o with list = true } r
    | "--verbose" :: r -> go { o with verbose = true } r
    | "--bail" :: r -> go { o with bail = true } r
    | "--manual" :: r -> go { o with manual = true } r
    | "--headed" :: r -> go { o with headed = true } r
    | "--jobs" :: v :: r -> int "--jobs" v (fun jobs -> go { o with jobs = Some (max 1 jobs) } r)
    | "--retries" :: v :: r -> int "--retries" v (fun retries -> go { o with retries } r)
    | "--browsers" :: v :: r -> int "--browsers" v (fun n -> go { o with browsers = max 1 n } r)
    | "--timeout" :: v :: r -> (
      match float_of_string_opt v with
      | Some s when s > 0. -> go { o with timeout = Some s } r
      | _ -> Error (Printf.sprintf "--timeout wants seconds, not %S" v))
    | "--screenshots" :: v :: r -> go { o with screenshots = Some v } r
    | "--color" :: r -> caps (fun c -> { c with color = true }); go o r
    | "--no-color" :: r -> caps (fun c -> { c with color = false }); go o r
    | "--ascii" :: r -> caps (fun c -> { c with unicode = false }); go o r
    | [ (("--grep" | "--only-file" | "--jobs" | "--retries" | "--browsers" | "--timeout" | "--screenshots") as flag) ] ->
      Error (flag ^ " wants a value")
    | other :: _ -> Error (Printf.sprintf "unknown option %S" other)
  in
  go default args

let instead = ref None

let command_line () =
  match !instead, Array.to_list Sys.argv with Some args, _ -> args | None, _ :: args -> args | None, [] -> []

let current =
  lazy
    (match command_line () with
     | ("--help" | "-h") :: _ -> print_string usage; exit 0
     | args -> ( match parse args with Ok o -> o | Error m -> prerr_string ("hunt: " ^ m ^ "\n" ^ usage); exit 2))

let get () = Lazy.force current

let named o name = match o.grep with None -> true | Some g -> Text.contains name g
let from_file o file = match o.only_file with None -> true | Some f -> file <> "" && Text.contains file f
