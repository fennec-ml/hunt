let tag = "[budget "

let default_ms =
  match Option.bind (Env.get "HUNT_BUDGET_MS") float_of_string_opt with Some f when f > 0. -> f | _ -> 50.

(* A machine that builds for many says nothing of how fast a test is. *)
let counts = Env.get "HUNT_BUDGET_MS" <> None || not (Env.on "CI" || Env.get "OPAM_PACKAGE_NAME" <> None)

let limit_s ?given ~counts ~library budget_ms =
  match given with
  | Some s -> s *. Float.max 1. (budget_ms /. 300.)
  | None -> Float.max (if counts && library <> "" then 30. else 300.) (budget_ms /. 10.)
let%test "a library's test is stopped after 30 s, one in a program of its own after 300" =
  let here = limit_s ~counts:true in
  here ~library:"shop" 50. = 30. && here ~library:"" 50. = 300.
let%test "on a CI machine each has 300 s" =
  let ci = limit_s ~counts:false in
  ci ~library:"shop" 50. = 300. && ci ~library:"" 50. = 300.
let%test "and a hundred times its budget, where that is more" =
  let here = limit_s ~counts:true in
  here ~library:"shop" 400. = 40. && here ~library:"" 400. = 300. && here ~library:"" 4000. = 400.
  && limit_s ~counts:false ~library:"shop" 4000. = 400.
let%test "HUNT_LIMIT_S goes for all, and is as much longer as a budget is over 300 ms" =
  let given ~counts = limit_s ~given:5. ~counts in
  given ~counts:true ~library:"shop" 50. = 5. && given ~counts:true ~library:"" 50. = 5. && given ~counts:false ~library:"shop" 300. = 5.
  && given ~counts:true ~library:"shop" 600. = 10. && given ~counts:false ~library:"" 600. = 10.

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
let%test "budgets" =
  of_name "plain" = Ok None
  && of_name "corpus [budget 300ms: 200 files]" = Ok (Some 300.)
  && of_name "x [budget 1.5s: slow]" = Ok (Some 1500.)
  && Result.is_error (of_name "x [budget 300ms]")
  && Result.is_error (of_name "x [budget 5 parsecs: far]")
