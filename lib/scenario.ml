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

let seconds (case : Hunt_unit.case) ~default = if case.budget > 0. then case.budget /. 1000. else default

exception Too_long of { seconds : float; slow : string }

let limited case ~default f =
  let seconds = seconds case ~default in
  match Limit.within seconds f with Ok () -> () | Error slow -> raise (Too_long { seconds; slow })

let explain = function
  | Too_long { seconds; slow } -> Printf.sprintf "still running after %.0f s%s. If it needs longer, say so in its name: \"... [budget <n>s: <why>]\"" seconds slow
  | e -> Hunt_unit.describe e
