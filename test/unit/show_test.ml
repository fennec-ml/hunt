module Show = Hunt_unit.Show

type tree = Leaf | Node of tree * int * tree
type person = { name : string; age : int }

let shown what expected v = Hunt_unit.check_eq what ~expected ~got:(Show.value v)

let%test_unit "values by their shape" =
  shown "int" "42" 42;
  shown "string" {|"a\nb"|} "a\nb";
  shown "text stays text" {|"café ☕ it's \"ok\" \255"|} "café ☕ it's \"ok\" \255";
  shown "float" "1.5" 1.5;
  shown "list" "[1; 2; 3]" [ 1; 2; 3 ];
  shown "strings" {|["a"; "b"]|} [ "a"; "b" ];
  shown "pair" {|("a", 1)|} ("a", 1);
  shown "record" {|("ada", 36)|} { name = "ada"; age = 36 };
  shown "int64" "7L" 7L

let%test_unit "a variant by its name, also one whose number is below zero" =
  let state = Show.(Variants [ ("Paid", None); ("Shipped", None); ("Lost", Some Bool) ]) in
  let shown expected v = Hunt_unit.check_eq "variant" ~expected ~got:(Show.shaped state v) in
  shown "`Paid" `Paid;
  shown "`Shipped" `Shipped;
  shown "`Lost true" (`Lost true)

let%test "a value that contains itself ends" =
  let rec ring = 1 :: 2 :: ring in
  String.length (Show.value ring) < 5000

let%test "functions and big trees are survivable" =
  let rec grow n = if n = 0 then Leaf else Node (grow (n - 1), n, grow (n - 1)) in
  Show.value (fun x -> x + 1) <> "" && String.length (Show.value (grow 12)) < 5000
