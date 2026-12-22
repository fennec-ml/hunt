module Diff = Hunt_unit.Diff

let apply edits = List.filter_map (function Diff.Keep l | Diff.Add l -> Some l | Diff.Drop _ -> None) edits
let undo edits = List.filter_map (function Diff.Keep l | Diff.Drop l -> Some l | Diff.Add _ -> None) edits

let%prop "the edits lead from one to the other" = fun (a : int list) (b : int list) ->
  let small l = List.filteri (fun i _ -> i < 60) l |> List.map (fun n -> string_of_int (abs n mod 4)) in
  let a = small a and b = small b in
  let edits = Diff.lines a b in
  apply edits = b && undo edits = a

let%golden "a changed line in its surroundings" =
  let text k = String.concat "\n" (List.init 12 (fun i -> if i = 6 then k else Printf.sprintf "line %d" i)) in
  Diff.strings ~expected:(text "old") ~got:(text "new")
  [@@is {|
    - expected
    + got
      ...
      line 3
      line 4
      line 5
    - old
    + new
      line 7
      line 8
      line 9
      ...
    |}]

let%golden "one line: a mark where they part" = Diff.strings ~expected:"Product #8 left" ~got:"Product #7 left"
  [@@is {|
    expected: "Product #8 left"
    got:      "Product #7 left"
                        ^
    |}]
let%golden "a trailing space can be seen" = Diff.strings ~expected:"total: 5" ~got:"total: 5 "
  [@@is {|
    expected: "total: 5"
    got:      "total: 5 "
                       ^
    |}]
