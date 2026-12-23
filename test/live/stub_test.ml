open Hunt.Http
module Stub = Hunt.Stub

let%http "what the app sends out" = fun () ->
  let got =
    sink (fun ~url ~received ->
        post (url ^ "/hook?id=7") ~json:(`Assoc [ ("event", `String "paid") ]) ~expect:[ status 200 ];
        eventually (fun () -> if received () = [] then failwith "nothing arrived"))
  in
  match got with
  | [ r ] -> Hunt.Unit.check_eq "delivery" ~expected:("POST", "/hook", [ ("id", "7") ], {|{"event":"paid"}|}) ~got:(r.Stub.meth, r.path, r.query, r.body)
  | l -> Hunt.Unit.fail (Printf.sprintf "%d deliveries" (List.length l))

(* a stub needs no app and no event loop *)
let%test_unit "mail" =
  let server = Stub.smtp () in
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, Stub.port server));
  let ic = Unix.in_channel_of_descr fd and oc = Unix.out_channel_of_descr fd in
  let say l = ignore (input_line ic); output_string oc (l ^ "\r\n"); flush oc in
  List.iter say [ "HELO me"; "MAIL FROM:<a@example.com>"; "RCPT TO:<b@example.com>"; "RCPT TO:<c@example.com>"; "DATA";
                  "Subject: Receipt\r\n\r\nThank you\r\n..\r\n."; "QUIT" ];
  let mails = Stub.await server 1 in
  Unix.close fd;
  Stub.close server;
  Hunt.Unit.check_eq "mail" ~expected:[ ("a@example.com", [ "b@example.com"; "c@example.com" ], "Receipt", "Thank you\n.") ]
    ~got:(List.map (fun (m : Stub.mail) -> (m.from, m.recipients, m.subject, m.body)) mails)

let () =
  let filled = ref 0 in
  let app =
    Hunt.App.prepared
      (fun dir -> incr filled; Unix.mkdir (Filename.concat dir "data") 0o755; Out_channel.with_open_bin (Filename.concat dir "data/seed") (fun oc -> output_string oc "Pears"))
      (fun dir -> Hunt.App.command ~env:(fun _ -> [ ("DEN", dir) ]) (fun port -> [ "app/server.exe"; string_of_int port ]))
  in
  suite "a folder prepared for the app" ~app (fun () ->
      get "/den" ~expect:[ body_is "Pears" ];
      assert (!filled = 1))

let%test "a stub that is closed takes no callers of the next one [budget 500ms: fifty servers]" =
  let ask () =
    let stub = Stub.websocket () in
    let port = Stub.port stub in
    Stub.close stub;
    match Unix.(let s = socket PF_INET SOCK_STREAM 0 in Fun.protect ~finally:(fun () -> close s) (fun () -> connect s (ADDR_INET (inet_addr_loopback, port)))) with
    | () -> false
    | exception Unix.Unix_error (ECONNREFUSED, _, _) -> true
  in
  List.for_all ask (List.init 50 ignore)
