let greeting hour = if hour < 12 then "Good morning" else "Good day"
let%test "from noon on it is day" = greeting 12 = "Good day"
let () = print_endline (greeting (Unix.localtime (Unix.gettimeofday ())).tm_hour)
