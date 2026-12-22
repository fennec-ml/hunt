type world = { env : Eio_unix.Stdenv.base; sw : Eio.Switch.t; options : Hunt_unit.Cli.t }

type t = {
  tier : string;
  case : Hunt_unit.case;
  manual : bool;
  app : App.t option;
  needs_app : bool;
  warm : (world -> int -> unit) option;
  run : world -> App.instance option -> Reporter.section -> unit;
}

let registered : t list ref = ref []

let add ~tier ?(manual = false) ?app ?(needs_app = true) ?warm case run =
  registered := { tier; case; manual; app; needs_app; warm; run } :: !registered

let all () = List.rev !registered

let by_hand name =
  let budget = match Hunt_unit.Budget.of_name name with Ok b -> Option.value b ~default:0. | Error m -> invalid_arg ("hunt: " ^ m) in
  { Hunt_unit.library = ""; name; file = ""; line = 0; budget }

let seconds (case : Hunt_unit.case) ~default = if case.budget > 0. then case.budget /. 1000. else default

exception Too_long of float

let limited (w : world) case ~default f =
  let s = seconds case ~default in
  match Eio.Time.with_timeout (Eio.Stdenv.clock w.env) s (fun () -> f (); Ok ()) with
  | Ok () -> ()
  | Error `Timeout -> raise (Too_long s)

let explain = function
  | Too_long s -> Printf.sprintf "still running after %.0f s. If it needs longer, say so in its name: \"... [budget <n>s: <why>]\"" s
  | e -> Hunt_unit.describe e
