module Cli = Hunt_unit.Cli
module Budget = Hunt_unit.Budget

let%test "options" =
  match Cli.parse [ "--grep"; "login"; "--jobs"; "3"; "--bail"; "--timeout"; "0.5" ] with
  | Ok o -> o.grep = Some "login" && o.jobs = Some 3 && o.bail && o.timeout = Some 0.5
  | Error _ -> false

let wrong args needle = match Cli.parse args with Ok _ -> false | Error m -> Hunt_unit.contains m needle

let%test "a mistake is named" =
  wrong [ "--gerp"; "x" ] "--gerp" && wrong [ "--jobs"; "many" ] "many" && wrong [ "--grep" ] "wants a value" && wrong [ "--timeout"; "-1" ] "-1"

let%test "every option is in the usage" =
  List.for_all (Hunt_unit.contains Cli.usage)
    [ "--grep"; "--only-file"; "--list"; "--verbose"; "--bail"; "--manual"; "--jobs"; "--retries"; "--timeout"; "--headed"; "--screenshots" ]

let%test "budgets" =
  Budget.of_name "plain" = Ok None
  && Budget.of_name "corpus [budget 300ms: 200 files]" = Ok (Some 300.)
  && Budget.of_name "x [budget 1.5s: slow]" = Ok (Some 1500.)
  && Result.is_error (Budget.of_name "x [budget 300ms]")
  && Result.is_error (Budget.of_name "x [budget 5 parsecs: far]")

let%test "a library's test is stopped after 30 s, one in a program of its own after 300" =
  let here = Budget.limit_s ~counts:true in
  here ~library:"shop" 50. = 30. && here ~library:"" 50. = 300.

let%test "on a CI machine each has 300 s" =
  let ci = Budget.limit_s ~counts:false in
  ci ~library:"shop" 50. = 300. && ci ~library:"" 50. = 300.

let%test "and a hundred times its budget, where that is more" =
  let here = Budget.limit_s ~counts:true in
  here ~library:"shop" 400. = 40. && here ~library:"" 400. = 300. && here ~library:"" 4000. = 400.
  && Budget.limit_s ~counts:false ~library:"shop" 4000. = 400.

let%test "HUNT_LIMIT_S goes for all, and is as much longer as a budget is over 300 ms" =
  let given ~counts = Budget.limit_s ~given:5. ~counts in
  given ~counts:true ~library:"shop" 50. = 5. && given ~counts:true ~library:"" 50. = 5. && given ~counts:false ~library:"shop" 300. = 5.
  && given ~counts:true ~library:"shop" 600. = 10. && given ~counts:false ~library:"" 600. = 10.
