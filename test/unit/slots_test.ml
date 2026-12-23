open Hunt_unit

let%test "a port is given once" = Slots.port 1 && not (Slots.port 1)

let%test "of two CPUs, as much as is idle" = Slots.idle ~ours:2. (0, 0, 2) (50, 200, 2) = 0.5
let%test "of ten that are half idle, as many as a quota lets us have" = Slots.idle ~ours:1. (0, 0, 10) (500, 1000, 10) = 1.
