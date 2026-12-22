(* The tests this program has, in the order they were registered. *)

type case = { library : string; name : string; file : string; line : int; budget : float }
type entry = { case : case; body : unit -> unit }

let registered : entry list ref = ref []
let add case body = registered := { case; body } :: !registered
let count () = List.length !registered

let by_hand name =
  let budget = match Budget.of_name name with Ok b -> Option.value b ~default:0. | Error m -> invalid_arg ("hunt: " ^ m) in
  { library = ""; name; file = ""; line = 0; budget }

let test name body = add (by_hand name) (fun () -> if not (body ()) then Check.fail "false")
let test_unit name body = add (by_hand name) body
