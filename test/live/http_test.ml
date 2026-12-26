open Hunt.Http

let refused part f = match f () with _ -> failwith "it passed" | exception Failure m -> Hunt.Unit.check (Printf.sprintf "%S in %S" part m) (contains m part)

let%http "one request is a test" = fun () -> get "/" ~expect:[ status 200; is_html; body_contains "Den" ]

let%http "a login" = fun () ->
  check "the page's form is sent, hidden fields and all" (fun () ->
      submit "/login" [ ("name", "ada"); ("password", "right") ] ~expect:[ redirect_to "/home"; has_cookie "session" ];
      get "/home" ~expect:[ status 200; body_contains "Hello, ada" ]);
  check "each check is a session of its own" (fun () -> get "/home" ~expect:[ redirect_to "/login" ]);
  check "a wrong password" (fun () -> submit "/login" [ ("name", "ada"); ("password", "nope") ] ~expect:[ status 401 ]);
  check "a hidden field, by itself" (fun () -> get "/login"; Hunt.Unit.check_eq "csrf" ~expected:"t&k" ~got:(hidden "csrf"));
  check "following" (fun () ->
      submit "/login" ~follow:true [ ("name", "bob"); ("password", "right") ] ~expect:[ status 200; body_contains "Hello, bob" ]);
  check "a form that is not there" (fun () -> refused "nick" (fun () -> submit "/login" [ ("nick", "x") ]));
  check "of several forms that fit, the page's own" (fun () -> submit "/notes" [] ~expect:[ body_is "/notes" ]);
  check "or the one that is named" (fun () -> submit "/notes" ~action:"/logout" [] ~expect:[ body_is "/logout" ]);
  check "never a guess" (fun () -> refused "~action: /tag, /untag" (fun () -> submit "/notes" [ ("tag", "x") ]));
  check "an id in its address is the page's to know, and the page is named as a browser names it" (fun () ->
      submit "/notes?page=2" ~action:"/drop" [] ~expect:[ body_contains "7 from http://"; body_contains "/notes?page=2" ];
      submit "/notes" ~action:"/drop" ~headers:[ ("Referer", "/elsewhere") ] [] ~expect:[ body_is "7 from /elsewhere" ];
      refused "~action: /keep?id=7, /keep?id=8" (fun () -> submit "/notes" ~action:"/keep" []);
      submit "/notes" ~action:"/keep?id=8" [] ~expect:[ status 404 ];
      submit "/drafts?page=2" [] ~expect:[ body_is "draft 9" ];
      submit "/drafts" ~action:"?id=8" [] ~expect:[ body_is "draft 8" ])

let%http "bodies" = fun () ->
  check "form" (fun () -> post "/echo" ~form:[ ("a", "1 2"); ("b", "&") ] ~expect:[ body_is "a=1%202&b=%26"; header_is "x-method" "POST" ]);
  check "json" (fun () -> put "/echo" ~json:(`Assoc [ ("a", `Int 1) ]) ~expect:[ body_is {|{"a":1}|} ]);
  check "multipart" (fun () ->
      post "/echo" ~multipart:[ field "k" "v"; file ~name:"f" ~filename:"a.txt" "bytes" ]
        ~expect:[ body_contains {|name="k"|}; body_contains {|filename="a.txt"|}; body_contains "bytes" ]);
  check "a megabyte" (fun () -> post "/echo" ~body:(String.make 1_000_000 'x') ~expect:[ body_length 1_000_000 ]);
  check "HEAD has none" (fun () -> head "/nope" ~expect:[ status 404 ])

let%http "a page, by what it holds" = fun () ->
  get "/shop" ~expect:[ html_has "button.add"; html_has_no ".nope"; html_text "h1" "Shop"; html_count "section" 2; html_attr "label=Colour" "id" "color" ];
  Hunt.Unit.check_eq "read" ~expected:([ "Pears"; "Plums" ], [ "#kept" ]) ~got:(read_texts "section p", read_attrs "section:has-text(\"Plums\") a" "href");
  refused "h1 is there: <h1>Shop" (fun () -> get "/shop" ~expect:[ html_has "h1 b" ]);
  get "/json" ~expect:[ body_golden "json.golden" ]

let%http "several who ask" = fun () ->
  let ada = client () and bob = client ~headers:[ ("Cookie", "session=bob") ] () in
  as_ ada (fun () -> submit "/login" [ ("name", "ada"); ("password", "right") ]);
  as_ bob (fun () -> get "/home" ~expect:[ html_text ".hello" "bob" ]);
  as_ ada (fun () -> get "/home" ~expect:[ html_text ".hello" "ada" ]);
  get "/home" ~expect:[ redirect_to "/login" ];
  as_ ada (fun () -> get "/logout"; get "/home" ~expect:[ redirect_to "/login" ])

let%http "a cookie" = fun () -> get "/remember" ~expect:[ has_cookie "session" ]; assert (cookie_opt "session" = Some "1")
let%http "is not the next test's" = fun () -> assert (cookie_opt "session" = None)

let%http "an answer that goes on" = fun () ->
  let is what expected got = Hunt.Unit.check_eq what ~expected ~got in
  stream "/events" (fun s ->
      is "first" ("tick", "1") (let e = Hunt.Stream.event s in (e.event, e.data));
      is "second" "2" (Hunt.Stream.event s).data;
      is "the rest" "data: 3\n\n" (Hunt.Stream.rest s);
      refused "ended" (fun () -> Hunt.Stream.line s));
  stream "/later" ~expect:[ status 503 ] (fun s -> refused "the response ended" (fun () -> Hunt.Stream.chunk s))

let%http "json" = fun () ->
  get "/json" ~expect:[ is_json; json_path_is "items.0.name" "pear"; json_length "items" 1; json_is "ok" (`Bool true); json_is_number "items.0.n" ];
  refused "items.1" (fun () -> get "/json" ~expect:[ json_has "items.1" ])

let%http "what fails says so" = fun () ->
  refused "404" (fun () -> get "/nope" ~expect:[ status 200 ]);
  refused "timed out" (fun () -> get "/slow" ~timeout:0.05);
  refused "over 0 ms" (fun () -> get "/" ~expect:[ max_elapsed 0. ]);
  refused "closed" (fun () -> get "/hang-up")

let%http "later" = fun () -> eventually (fun () -> get "/later" ~expect:[ body_is "done" ])

let%http "many at once" = fun () ->
  (* far more than it takes: this runs beside other builds, and on machines of every kind *)
  load ~clients:20 ~calls:2000 (fun () -> get "/" ~expect:[ status 200 ]) |> Hunt.Load.expect ~p99:5000.

let () =
  suite "https, with a certificate nobody signed" ~app:(Hunt.App.command ~https:true (fun port -> [ "app/secure.exe"; string_of_int port ])) (fun () ->
      get "/" ~expect:[ status 200; json_path_is "via" "tls" ])
