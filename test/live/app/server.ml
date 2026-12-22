(* The site hunt's own tests visit: a login with a CSRF token, a shop page full of things that take their time, and answers
   of every shape. State is this process's own, so each test file has a fresh one. *)

module Stub = Hunt.Stub

let html ?status ?(headers = []) body =
  Stub.reply ?status ~headers:(("Content-Type", "text/html; charset=utf-8") :: headers)
    (Printf.sprintf "<!doctype html><html><head><title>Den</title><link rel=icon href=\"data:,\"></head><body>%s</body></html>" body)

let redirect ?(headers = []) location = Stub.reply ~status:303 ~headers:(("Location", location) :: headers) ""
let cookie (r : Stub.request) name =
  List.find_map
    (fun (k, v) -> if String.lowercase_ascii k <> "cookie" then None else
        List.find_map (fun kv -> match String.split_on_char '=' (String.trim kv) with [ k; v ] when k = name -> Some v | _ -> None) (String.split_on_char ';' v))
    r.headers

let field (r : Stub.request) name =
  List.find_map (fun kv -> match String.split_on_char '=' kv with [ k; v ] when k = name -> Some v | _ -> None) (String.split_on_char '&' r.body)
  |> Option.value ~default:""

let shop = {|
<h1>Shop</h1>
<button class="add">Add to cart</button> <span class="count">0</span>
<button class="slow">Load</button> <div class="late" style="display:none">Loaded</div>
<button class="gone">Dismiss</button>
<button class="off" disabled>Off</button>
<label>Your name * <input name="name"></label>
<label for="color">Colour</label><select id="color"><option value="r">Red</option><option value="g">Green</option></select>
<label><input type="checkbox" class="gift"> Gift</label>
<div class="editor" contenteditable></div>
<input type="file" name="cv" style="display:none"><output class="file"></output>
<ul class="a"><li draggable="true" class="card">Card</li></ul><ul class="b" style="min-height:20px"></ul>
<section class="cart"><p>Pears</p><a href="#removed">Remove</a></section>
<section class="saved"><p>Plums</p><a href="#kept">Remove</a></section>
<form action="/found"><input name="q"></form>
<time></time>
<script>
  const $ = (s) => document.querySelector(s);
  $(".add").onclick = () => { $(".count").textContent = +$(".count").textContent + 1; };
  $(".slow").onclick = () => setTimeout(() => { $(".late").style.display = ""; }, 120);
  $(".gone").onclick = () => setTimeout(() => $(".gone").remove(), 60);
  $("[name=cv]").onchange = async (e) => { const f = e.target.files[0]; $(".file").textContent = f.name + ":" + f.type + ":" + await f.text(); };
  $(".card").ondragstart = (e) => e.dataTransfer.setData("text", "card");
  $(".b").ondragover = (e) => e.preventDefault();
  $(".b").ondrop = (e) => { if (e.dataTransfer.getData("text") === "card") $(".b").append($(".card")); };
  $("time").textContent = new Date().toISOString();
</script>|}

let tries = Atomic.make 0

let answer (r : Stub.request) =
  let user = cookie r "session" in
  match r.meth, r.path with
  | "GET", "/" -> html {|<h1>Den</h1><a href="/shop">Shop</a>|}
  | "GET", "/login" ->
    html ~headers:[ ("Set-Cookie", "seen=1; Path=/") ]
      {|<form method=post action=/search><input name=q></form>
        <form method=post action=/login><input type=hidden name=csrf value="t&amp;k"><input name=name><input type=password name=password><button>Log in</button></form>|}
  | "POST", "/login" ->
    if field r "csrf" <> "t%26k" then html ~status:403 "no token"
    else if field r "password" <> "right" then html ~status:401 "wrong password"
    else redirect "/home" ~headers:[ ("Set-Cookie", "session=" ^ field r "name" ^ "; Path=/; HttpOnly") ]
  | "GET", "/home" -> ( match user with Some u -> html ("<p class=hello>Hello, " ^ u ^ "</p>") | None -> redirect "/login")
  | "GET", "/notes" ->
    html {|<form method=post action="/logout"></form><form method=post action="/notes?new=1"><input name=note></form><form method=post action="/tag"><input name=tag></form><form method=post action="/untag"><input name=tag></form>|}
  | "POST", ("/notes" | "/logout" | "/tag" | "/untag") -> Stub.reply r.path
  | "GET", "/shop" -> html shop
  | "GET", "/found" -> html ("<p>Results for " ^ Option.value (List.assoc_opt "q" r.query) ~default:"" ^ "</p>")
  | "GET", "/broken" -> html "<p>Hm</p><script>console.error('no price for pears')</script>"
  | "GET", "/moving" -> html "<style>@keyframes a{to{transform:translate(200px)}} div{width:40px;height:40px;background:teal;animation:a 1s infinite}</style><div></div>"
  | "GET", "/worker.js" -> Stub.reply ~headers:[ ("Content-Type", "text/javascript") ] "// a service worker"
  | "GET", "/json" -> Stub.json (`Assoc [ ("items", `List [ `Assoc [ ("name", `String "pear"); ("n", `Int 2) ] ]); ("ok", `Bool true) ])
  | "GET", "/logout" -> redirect "/" ~headers:[ ("Set-Cookie", "session=; Path=/; Max-Age=0") ]
  | "GET", "/events" -> Stub.stream ~every:0.02 ~headers:[ ("Content-Type", "text/event-stream") ] [ "event: tick\ndata: 1\n"; "\ndata: 2\n\n"; "data: 3\n\n" ]
  | "GET", "/later" -> if Atomic.fetch_and_add tries 1 < 3 then Stub.reply ~status:503 "" else Stub.reply "done"
  | "GET", "/slow" -> Stub.after 2. (Stub.reply "slow")
  | "GET", "/hang-up" -> Stub.hang_up
  | _, "/echo" -> Stub.reply ~headers:[ ("X-Method", r.meth); ("Content-Type", "text/plain") ] r.body
  | _ -> html ~status:404 "nothing here"

let () =
  let port = int_of_string Sys.argv.(1) in
  ignore (Stub.http ~port ~handler:answer ());
  Printf.printf "listening on %d\n%!" port;
  while true do Unix.sleep 3600 done
