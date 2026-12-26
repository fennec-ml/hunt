let%test "a condition" = 2 * 3 = 6
let%test_unit "checks" = Hunt_unit.check_eq "lowercase" ~expected:"abc" ~got:(String.lowercase_ascii "ABC")

let%test_unit "an expected exception" = Hunt_unit.check_raises "hd" (function Failure _ -> true | _ -> false) (fun () -> List.hd [])

type order = { id : int; items : string list }

let%fixture sample = { id = 7; items = [ "apple"; "pear" ] }
let%fixture larger () = { sample with items = List.init 3 string_of_int }
let%test "fixtures" = sample.id = 7 && (larger ()).items = [ "0"; "1"; "2" ]

type%fixture receipt = { of_ : order; paid : bool }
exception%fixture Unpaid of receipt

module%fixture Shop = struct
  let is_open = true
  let pay r = if r.paid then r.of_.id else raise (Unpaid r)
end

module%fixture Ids = Set.Make (Int)

let%test_unit "types, exceptions and modules of the tests" =
  let receipt = { of_ = sample; paid = false } in
  Hunt_unit.check_raises "not paid" (fun e -> e = Unpaid receipt) (fun () -> Shop.pay receipt);
  Hunt_unit.check "open" (Shop.is_open && Ids.mem 7 (Ids.singleton sample.id))

let%prop "a property over such a type" = fun (r : receipt) -> { r with paid = true }.of_ = r.of_

(* ── watching a condition changes neither its types nor its meaning ── *)

module Money = struct
  type t = Cents of int

  let ( = ) (Cents a) (Cents b) = Int.equal a b
  let equal = ( = )
end

let%test "the comparison in scope is the one applied" = Money.(Cents 3 = Cents 3) && Money.equal (Cents 1) (Cents 1)
let%test "literals keep their expected type" = (let open Int64 in equal 3L (add 1L 2L)) && Float.equal 1. 1.
let%test "the right side of && waits for the left" = (not (1 = 2 && failwith "never")) && true

let%test "branches" =
  match List.length [ 1 ] with
  | 1 -> if true then 1 < 2 else false
  | _ -> false

let%test "try" = try int_of_string "x" = 1 with Failure _ -> 1 <> 2

type (_, _) witness = Same : ('a, 'a) witness

let%test "a refining match" =
  let f : type a. (a, int) witness -> a -> bool = fun Same n -> n = 3 in
  f Same 3

let%test "|| takes the other side" = (1 = 2 || String.contains "abc" 'c') && not (String.contains "abc" 'd')
let%test "a call with labels" = Hunt_unit.Show.value (ListLabels.init ~len:3 ~f:Fun.id |> List.map (fun x -> x)) = "[0; 1; 2]" && StringLabels.starts_with ~prefix:"ab" "abc"
let%test "every element" = List.for_all (fun (a, b) -> a = b) [ (1, 1); (2, 2) ] && [ 1; 2 ] |> List.for_all (function 1 -> true | n -> n > 1)
let%test "equality of a container" = List.equal Int.equal [ 1 ] [ 1 ]

let%test "a witness among the arguments" =
  let is : type a. (a, int) witness -> a -> bool = fun Same n -> n = 3 in
  let same = Same and three = 3 in
  is same three

let%test "what is raised" = Hunt_unit.raised (fun () -> List.hd []) = Some (Failure "hd") && Hunt_unit.raised ignore = None

let%test "files of its own" =
  let left = ref "" in
  Hunt_unit.with_files [ ("a/b.txt", "text") ] (fun dir -> left := dir; Sys.file_exists (Filename.concat dir "a/b.txt")) && not (Sys.file_exists !left)

let%test "what is printed" =
  Hunt_unit.printed (fun () -> print_string "one "; Printf.printf "%d " 2; Format.printf "three%!"; ignore (Sys.command "echo ' four'")) = "one 2 three four\n"

let%test_unit "skipped" = Hunt_unit.skip "it shows how"

(* ── properties ── *)

let%prop "one argument" = fun (l : int list) -> List.rev (List.rev l) = l
let%prop "several" = fun (a : string) (b : string) -> String.length (a ^ b) = String.length a + String.length b
let%prop "nested" = fun (x : (int * bool, string) result option) -> x = x

let%prop "a precondition" = fun (a : int) (b : int) ->
  Hunt_prop.assume (b <> 0);
  (a / b * b) + (a mod b) = a

let%prop "a generator of one's own" =
  Hunt_prop.(forall ~print:Print.int Gen.(int_range 0 100)) (fun n -> n >= 0 && n <= 100)

let gen_order = Hunt_prop.Gen.(map (fun id -> { id; items = [] }) nat)
let%prop "a type of the project" = fun (o : order) -> o.id >= 0

module Shape = struct
  type kind = Round | Edged of { corners : int; sharp : bool }
  type 'a tagged = { tag : [ `Old | `New of int ]; it : 'a }
  type tree = Leaf | Node of tree tagged * tree | Many of tree list | Forest of forest
  and forest = Trees of tree * forest | End
end

let rec depth : Shape.tree -> int = function
  | Leaf -> 0
  | Node (l, r) -> 1 + max (depth l.it) (depth r)
  | Many l -> 1 + List.fold_left (fun d t -> max d (depth t)) 0 l
  | Forest f -> 1 + depth_of f

and depth_of = function End -> 0 | Trees (t, f) -> 1 + max (depth t) (depth_of f)

type op = Push of int | Pop

let%prop "a type of this file, by its definition" = fun (t : Shape.tree) (k : Shape.kind) -> depth t < 60 && match k with Round -> true | Edged _ -> true

let%prop "a stack behaves like a list" = fun (ops : op list) ->
  let stack = Stack.create () in
  let model = List.fold_left (fun m op -> match op, m with
    | Push n, _ -> Stack.push n stack; n :: m
    | Pop, _ :: rest -> ignore (Stack.pop stack); rest
    | Pop, [] -> []) [] ops in
  List.of_seq (Stack.to_seq stack) = model

let%prop "five arguments" = fun (a : int) (b : int) (c : bytes) (_ : char) (_ : Shape.kind Shape.tagged option) -> a + b + Bytes.length c = Bytes.length c + b + a

let%prop "two implementations agree" =
  Hunt_prop.agree ~print:Hunt_prop.Print.(list int) Hunt_prop.Gen.(list int) (List.fold_left ( + ) 0) (fun l -> List.fold_right ( + ) l 0)
