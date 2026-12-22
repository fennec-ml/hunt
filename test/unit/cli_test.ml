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
    [ "--grep"; "--only-file"; "--list"; "--verbose"; "--bail"; "--manual"; "--jobs"; "--retries"; "--timeout"; "--headed"; "--browsers"; "--screenshots" ]

let%test "budgets" =
  Budget.of_name "plain" = Ok None
  && Budget.of_name "corpus [budget 300ms: 200 files]" = Ok (Some 300.)
  && Budget.of_name "x [budget 1.5s: slow]" = Ok (Some 1500.)
  && Result.is_error (Budget.of_name "x [budget 300ms]")
  && Result.is_error (Budget.of_name "x [budget 5 parsecs: far]")
