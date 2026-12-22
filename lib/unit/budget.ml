let tag = "[budget "

let default_ms =
  match Option.bind (Env.get "HUNT_BUDGET_MS") float_of_string_opt with Some f when f > 0. -> f | _ -> 50.

let of_name name =
  match Text.index_of name tag with
  | None -> Ok None
  | Some i -> (
    let rest = String.sub name i (String.length name - i) in
    let unit = function "ms" -> 1. | "s" -> 1000. | "m" -> 60_000. | _ -> 0. in
    match Scanf.sscanf rest "[budget %f%[a-z]:%s@]" (fun n u why -> (n *. unit u, String.trim why)) with
    | ms, why when ms > 0. && why <> "" -> Ok (Some ms)
    | _ | (exception _) -> Error (Printf.sprintf "%S: a budget reads [budget <n>ms: <why>] (or s, or m), the reason included" name))
