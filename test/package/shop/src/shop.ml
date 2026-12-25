let price = function "plum" -> 3 | _ -> 0
let%test "what the interface hides" = price "pear" = 0

let total prices = List.fold_left ( + ) 0 prices
let%test "three plums" = total (List.init 3 (fun _ -> price "plum")) = 9
let%prop "the order does not matter" = fun (prices : int list) -> total prices = total (List.rev prices)
