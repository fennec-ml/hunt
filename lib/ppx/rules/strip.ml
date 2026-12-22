open Ppxlib

(* a flag beats the build's own answer *)
let flag = ref None
let cookie = ref false

let () =
  Driver.add_arg "-hunt-drop" (Arg.Unit (fun () -> flag := Some true)) ~doc:" Drop every test (a release build does)";
  Driver.add_arg "-hunt-keep" (Arg.Unit (fun () -> flag := Some false)) ~doc:" Keep the tests, in a release build too";
  Driver.Cookies.add_simple_handler "inline_tests" Ast_pattern.(estring __) ~f:(fun v -> cookie := v = Some "disabled")

let dropped () = Option.value !flag ~default:!cookie
