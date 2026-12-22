let%test "a condition" = 2 * 3 = 6
let%test_unit "checks" = Hunt_unit.check_eq "lowercase" ~expected:"abc" ~got:(String.lowercase_ascii "ABC")

let%test_unit "an expected exception" = Hunt_unit.check_raises "hd" (function Failure _ -> true | _ -> false) (fun () -> List.hd [])

type order = { id : int; items : string list }

let%fixture sample = { id = 7; items = [ "apple"; "pear" ] }
let%fixture larger () = { sample with items = List.init 3 string_of_int }
let%test "fixtures" = sample.id = 7 && (larger ()).items = [ "0"; "1"; "2" ]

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

let%prop "two implementations agree" =
  Hunt_prop.agree ~print:Hunt_prop.Print.(list int) Hunt_prop.Gen.(list int) (List.fold_left ( + ) 0) (fun l -> List.fold_right ( + ) l 0)
