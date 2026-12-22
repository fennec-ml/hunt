module Golden = Hunt_unit.Golden

let%test_unit "a file beside the test" = Golden.file "golden.txt" "kept in a file\n"

let%test "a changed answer says how to accept it" =
  match Golden.file "golden.txt" "something else\n" with
  | () -> false
  | exception e -> Hunt_unit.contains (Hunt_unit.describe e) "HUNT_UPDATE=1"

let%golden "one line" = "plain" [@@is {|plain|}]
let%golden "several lines, indented with the code" = "<ul>\n  <li>one</li>\n</ul>" [@@is {|
    <ul>
      <li>one</li>
    </ul>
    |}]

let%prop "what is written is what is read" = fun (s : string) ->
  let literal = Golden.literal ~indent:4 s in
  let start = String.index literal '|' + 1 and stop = String.rindex literal '|' in
  String.contains s '\r' || Golden.same ~expected:(String.sub literal start (stop - start)) ~got:s
