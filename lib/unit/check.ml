(* What a test says when it fails. *)

exception Check_failed of string

let fail message = raise (Check_failed message)
let check what cond = if not cond then fail ("check failed: " ^ what)

let differ ?show expected got =
  if Show.is_string expected && Show.is_string got then Diff.strings ~expected:(Obj.magic expected : string) ~got:(Obj.magic got : string)
  else
    let show = Option.value show ~default:Show.value in
    Diff.strings ~expected:(show expected) ~got:(show got)

let check_eq ?show ?(equal = ( = )) what ~expected ~got = if not (equal expected got) then fail (what ^ "\n" ^ differ ?show expected got)

let check_raises what expected f =
  match f () with
  | _ -> fail (what ^ ": nothing was raised")
  | exception e when expected e -> ()
  | exception e -> fail (Printf.sprintf "%s: raised %s" what (Printexc.to_string e))

let raised f = match f () with _ -> None | exception e -> Some e

exception Skipped of string

let skip why = raise (Skipped why)

let median_ms ?(runs = 9) f =
  ignore (Sys.opaque_identity (f ()));
  let one _ = let from = Sys_stubs.now_ns () in ignore (Sys.opaque_identity (f ())); float (Sys_stubs.now_ns () - from) /. 1e6 in
  List.nth (List.sort compare (List.init runs one)) (runs / 2)

let describe = function
  | Check_failed m | Failure m -> m
  | Golden.Mismatch { expected; got; how } -> Golden.explain ~expected ~got ~how
  | e -> (
    let what = Printexc.to_string e in
    match Printexc.get_backtrace () with "" -> what | trace -> what ^ "\n" ^ String.trim trace)
