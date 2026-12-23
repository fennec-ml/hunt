open Hunt_unit

(* the first of them may be with another build *)
let%test "a port is given once" = List.exists (fun p -> Slots.port p && not (Slots.port p)) [ 1; 2; 3; 4; 5 ]

let%test "of two CPUs, as much as is idle" = Slots.idle ~ours:2. (0, 0, 2) (50, 200, 2) = 0.5
let%test "of ten that are half idle, as many as a quota lets us have" = Slots.idle ~ours:1. (0, 0, 10) (500, 1000, 10) = 1.
