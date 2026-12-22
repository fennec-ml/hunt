open Hunt.Http
module Ws = Hunt.Websocket
module Stub = Hunt.Stub

let refused part f = match f () with _ -> failwith "it passed" | exception Failure m -> Hunt.Unit.check (Printf.sprintf "%S in %S" part m) (contains m part)
let is what expected got = Hunt.Unit.check_eq what ~expected ~got

let%http "a conversation" = fun () ->
  let room = Stub.websocket () ~greeting:[ "welcome" ] ~handler:(fun s -> if s = "both" then [ "one"; "two" ] else [ String.uppercase_ascii s ]) in
  Fun.protect ~finally:(fun () -> Stub.close room) @@ fun () ->
  let long = String.make 70_000 'x' in
  websocket (Stub.url room) (fun ws ->
      is "greeting" "welcome" (Ws.receive ws);
      Ws.send ws "héllo";
      is "answer" (String.uppercase_ascii "héllo") (Ws.receive ws);
      Ws.send ws "both";
      is "in order" [ "one"; "two" ] (let a = Ws.receive ws in [ a; Ws.receive ws ]);
      Ws.send ws ~binary:true long;
      is "a long one" (String.uppercase_ascii long) (Ws.receive ws);
      Ws.quiet ws;
      refused "no message arrived within 0.05 s" (fun () -> Ws.receive ~within:0.05 ws);
      Ws.close ~code:4001 ws;
      is "goodbye" (4001, "") (Ws.closed ws);
      refused "the server closed the connection (4001)" (fun () -> Ws.receive ws));
  is "recorded" [ "héllo"; "both"; long ] (Stub.received room)

let%http "many send at once, each message whole" = fun () ->
  let room = Stub.websocket () in
  Fun.protect ~finally:(fun () -> Stub.close room) @@ fun () ->
  let messages = List.init 12 (fun i -> String.make 200_000 (Char.chr (97 + i))) in
  websocket (Stub.url room) (fun ws ->
      Eio.Fiber.List.iter (Ws.send ws) messages;
      Ws.close ws;
      is "goodbye" (1000, "") (Ws.closed ws));
  is "every one" messages (List.sort compare (Stub.received room))

let%http "a server that does not speak it" = fun () ->
  refused "answered 404" (fun () -> websocket "/nope" ignore)
