let tag = "[budget "

let default_ms =
  match Option.bind (Env.get "HUNT_BUDGET_MS") float_of_string_opt with Some f when f > 0. -> f | _ -> 50.

(* A machine that builds for many says nothing of how fast a test is. *)
let counts = Env.get "HUNT_BUDGET_MS" <> None || not (Env.on "CI" || Env.get "OPAM_PACKAGE_NAME" <> None)

let limit_s ?given ~counts ~library budget_ms =
  match given with
  | Some s -> s *. Float.max 1. (budget_ms /. 300.)
  | None -> Float.max (if counts && library <> "" then 30. else 300.) (budget_ms /. 10.)

let still_running ~seconds more = Printf.sprintf "still running after %g s%s. If it needs longer, say so in its name: \"... [budget <n>s: <why>]\"" seconds more

let of_name name =
  match Text.index_of name tag with
  | None -> Ok None
  | Some i -> (
    let rest = String.sub name i (String.length name - i) in
    let unit = function "ms" -> 1. | "s" -> 1000. | "m" -> 60_000. | _ -> 0. in
    match Scanf.sscanf rest "[budget %f%[a-z]:%s@]" (fun n u why -> (n *. unit u, String.trim why)) with
    | ms, why when ms > 0. && why <> "" -> Ok (Some ms)
    | _ | (exception _) -> Error (Printf.sprintf "%S: a budget reads [budget <n>ms: <why>] (or s, or m), the reason included" name))
