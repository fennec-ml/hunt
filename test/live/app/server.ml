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

(* what a page can do besides showing something *)
let workshop = {|
<h1>Workshop</h1>
<button id="ask" onclick="$('#said').textContent = String(confirm('Delete it?'))">Delete</button>
<button id="name" onclick="$('#said').textContent = String(prompt('Your name?'))">Name</button>
<button id="tell" onclick="alert('Saved'); $('#said').textContent = 'told'">Save</button>
<button id="twice">Twice</button> <span class="menu">Menu<i hidden>Open</i></span>
<output id="said"></output>
<ul><li>Pears <button>Remove</button></li><li>Plums <button>Remove</button></li><li hidden>Figs <button>Remove</button></li></ul>
<a href="/found?q=new" target="_blank">In a new tab</a> <a href="#" onclick="window.open('/popup'); return false">Popup</a> <a href="/export">Export</a> <a href="/found?q=gone">Away</a>
<iframe src="/found?q=inside" style="border:3px solid"></iframe>
<div class="host"></div>
<input name="keys" value="a"><input type="date" name="day"><input readonly name="fixed" value="1"><input name="off" disabled>
<label><input type="checkbox" name="box" style="opacity:0;position:absolute;width:0;height:0"> Fancy</label>
<div class="far" style="margin-top:3000px;color:rgb(1, 2, 3)">Far down</div>
<div class="grip" style="width:30px;height:30px;background:teal">=</div><div class="slot" style="width:200px;height:60px">slot</div>
<script>
  const $ = (s) => document.querySelector(s), say = (s) => { $("#said").textContent = s; };
  $("#twice").ondblclick = (e) => say("twice " + e.isTrusted);
  $("#twice").oncontextmenu = (e) => { e.preventDefault(); say("right"); };
  $("#twice").onclick = (e) => { if (e.shiftKey) say("shift"); };
  $(".menu").onmouseenter = () => { $(".menu i").hidden = false; };
  document.querySelectorAll("li button").forEach((b) => b.onclick = () => say(b.parentNode.firstChild.data.trim()));
  $(".host").attachShadow({ mode: "open" }).innerHTML = "<label>Secret <input></label><button>Deep</button>";
  $(".host").shadowRoot.querySelector("button").onclick = () => say("deep");
  $("[name=keys]").onkeydown = (e) => { document.title += e.key; if (e.key === "k" && (e.metaKey || e.ctrlKey)) say("search"); };
  let held = false;
  $(".grip").onmousedown = () => { held = true; };
  $(".slot").onmousemove = (e) => { if (held && e.buttons === 1) $(".slot").textContent = "over"; };
  $(".slot").onmouseup = () => { if (held) say("dropped"); };
  $("[name=box]").onchange = (e) => say("box " + e.target.checked);
</script>|}

(* a button that runs away as the mouse comes near, once *)
let fleeing = {|<style>button{position:absolute;left:20px;top:20px}</style><button id="b">Catch me</button><p id="said"></p>
<script>const b = document.getElementById("b"); let fled = false, wrong = 0;
document.onmousedown = (e) => { if (e.target !== b) wrong++; };
b.onmouseenter = () => { if (!fled) { fled = true; b.style.left = "400px"; } };
b.onclick = () => { document.getElementById("said").textContent = "caught, " + wrong + " wrong"; };</script>|}

let idle = {|<p id="said">here</p><time></time><script>
  const out = document.getElementById("said"), show = () => { document.querySelector("time").textContent = new Date().toISOString(); };
  setTimeout(() => { out.textContent = "signed out"; show(); }, 600000); let n = 0; setInterval(() => { document.title = String(++n); }, 60000); show();</script>|}

let place = {|<p id="said"></p><script>
  const m = (q) => matchMedia(q).matches ? 1 : 0;
  document.getElementById("said").textContent = [m("(prefers-color-scheme: dark)"), m("(prefers-reduced-motion: reduce)"), m("(pointer: coarse)"), navigator.language,
    Intl.DateTimeFormat().resolvedOptions().timeZone, (1234.5).toLocaleString()].join(" ");
  navigator.geolocation.getCurrentPosition((p) => { document.title = String(p.coords.latitude); });</script>|}

let prices = {|<p id="said">wait</p><script>
  fetch("/prices?day=1").then(async (r) => { document.getElementById("said").textContent = r.status + " " + await r.text(); });
  fetch("https://pay.example/v1", { method: "PUT", body: "x", credentials: "include" }).then(async (r) => { document.title = await r.text(); }, () => { document.title = "unreachable"; });</script>|}

let socket = Stub.websocket ~handler:(fun m -> [ "got " ^ m ]) ()

(* what takes its time, and what a page does with a clipboard, a socket, a tab in the background *)
let counter () = Printf.sprintf {|<h1>Counter</h1>
<button id="pay">Pay</button> <button id="send">Order</button> <button id="hold">Hold to send</button> <button id="copy">Copy</button> <button id="late">Menu</button>
<output id="said"></output><p id="open"></p><textarea></textarea><div class="drop" tabindex="0">Drop</div><p id="stored"></p>
<script>
  const $ = (s) => document.querySelector(s), say = (s) => { $("#said").textContent = s; };
  $("#pay").onclick = async () => { $("#pay").disabled = true; say("Paying"); const r = await fetch("/echo", { method: "POST", body: "pay 12" }); $("#pay").disabled = false; say("Paid: " + await r.text()); };
  const ws = new WebSocket("%s"); let n = 0;
  ws.onopen = () => { $("#open").textContent = "open"; }; ws.onclose = () => { $("#open").textContent = "closed"; };
  ws.onmessage = (e) => say(e.data);
  $("#send").onclick = () => { say("Sending"); ws.send("ping"); ws.send("order " + ++n); };
  let timer, patience = 150; $("#hold").onmousedown = () => { say("Hold on"); timer = setTimeout(() => say("Sent"), patience); }; $("#hold").onmouseup = () => { clearTimeout(timer); document.title = "up"; };
  $("#copy").onclick = () => navigator.clipboard.writeText("code 7");
  $(".drop").onpaste = (e) => { e.preventDefault(); say("pasted " + e.clipboardData.getData("text/plain")); };
  document.addEventListener("visibilitychange", () => say(document.visibilityState));
  $("#stored").textContent = localStorage.getItem("draft");
  setTimeout(() => { $("#late").onclick = () => say("menu"); }, 300);
</script>|} (Stub.url socket)

let wide = {|<style>body{margin:0}</style><h1>Orders</h1><div style="overflow-x:auto"><p style="width:2000px">scrolls by itself</p></div>
<table class="orders" style="width:900px"><tr><td>Ada</td><td>12</td></tr></table>|}

let desk = {|<nav aria-label="Main"><a href="/orders">Orders</a> <a>No link</a></nav>
<section class=drawer><h2>Cart</h2><button class=pay><img alt="Card" src="data:,"> Pay <span aria-hidden=true>&times;</span></button><button hidden>Off</button></section>
<dialog open aria-labelledby=t style="position:static"><b id=t>Delete it?</b><input type=submit value="Yes"><input type=submit><button aria-label="Close">x</button></dialog>
<label for=m>Mail *</label><input id=m type=email><div role=alert>Gone</div><div role=button>Save all</div><a role=button href=/>Save</a>
<table><caption>Orders</caption><tr><th>Name<th>Sum<tr><td>Ada<td>12</table><fieldset><legend>Size</legend><label><input type=radio name=s> Small</label></fieldset>|}

let tries = Atomic.make 0
let asked = Atomic.make 0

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
    html {|<form method=post action="/logout"></form><form method=post action="/notes?new=1"><input name=note></form><form method=post action="/tag"><input name=tag></form><form method=post action="/untag"><input name=tag></form><form method=post action="/drop?id=7"></form><form method=post action="/keep?id=7"></form><form method=post action="/keep?id=8"></form>|}
  | "POST", "/drop" -> Stub.reply (List.assoc "id" r.query ^ " from " ^ Option.value (List.assoc_opt "referer" (List.map (fun (k, v) -> (String.lowercase_ascii k, v)) r.headers)) ~default:"nowhere")
  | "GET", "/drafts" -> html {|<form method=post action="?id=9"></form>|}
  | "POST", "/drafts" -> Stub.reply ("draft " ^ List.assoc "id" r.query)
  | "POST", ("/notes" | "/logout" | "/tag" | "/untag") -> Stub.reply r.path
  | "GET", "/shop" -> html shop
  | "GET", "/den" -> Stub.reply (In_channel.with_open_bin (Filename.concat (Sys.getenv "DEN") "data/seed") In_channel.input_all)
  | "GET", "/now" -> html (Printf.sprintf {|<p id="app">%.0f</p><p id="page"></p><script>document.querySelector("#page").textContent = Math.round(Date.now() / 1000)</script>|} (Unix.time ()))
  | _, "/remember" -> Stub.reply ~headers:[ ("Set-Cookie", "brief=1; Path=/; Max-Age=600"); ("Set-Cookie", "session=1; Path=/") ] "ok"
  | "GET", "/found" -> html ("<p>Results for " ^ Option.value (List.assoc_opt "q" r.query) ~default:"" ^ "</p>")
  | "GET", "/workshop" -> html workshop
  | "GET", "/desk" -> html desk
  | "GET", "/counter" -> html (counter ())
  | "GET", "/wide" -> html wide
  | "GET", "/fleeing" -> html fleeing
  | "GET", "/idle" -> html idle
  | "GET", "/place" -> html place
  | "GET", "/pays" -> html prices
  | "GET", "/export" -> Stub.reply ~headers:[ ("Content-Type", "text/csv"); ("Content-Disposition", "attachment; filename=\"fruit.csv\"") ] "pears,2\n"
  | "GET", "/popup" -> html "<button onclick=\"opener.document.querySelector('#said').textContent = 'from the popup'; close()\">Tell</button>"
  | "GET", "/holes" -> html "<script src='/no.js'></script>"
  | "GET", "/broken" -> html "<p>Hm</p><script>console.error('no price for pears')</script>"
  | "GET", "/moving" -> html "<style>@keyframes a{to{transform:translate(200px)}} div{width:40px;height:40px;background:teal;animation:a 1s infinite}</style><div></div>"
  | "GET", "/worker.js" -> Stub.reply ~headers:[ ("Content-Type", "text/javascript") ] "// a service worker"
  | "GET", "/json" -> Stub.json (`Assoc [ ("items", `List [ `Assoc [ ("name", `String "pear"); ("n", `Int 2) ] ]); ("ok", `Bool true) ])
  | "GET", "/logout" -> redirect "/" ~headers:[ ("Set-Cookie", "session=; Path=/; Max-Age=0") ]
  | "GET", "/events" -> Stub.stream ~every:0.02 ~headers:[ ("Content-Type", "text/event-stream") ] [ "event: tick\ndata: 1\n"; "\ndata: 2\n\n"; "data: 3\n\n" ]
  | "GET", "/later" -> if Atomic.fetch_and_add tries 1 < 3 then Stub.reply ~status:503 "" else Stub.reply "done"
  | "GET", "/ask" -> Atomic.incr asked; Stub.reply ""
  | "GET", "/asked" -> Stub.reply (string_of_int (Atomic.get asked))
  | "GET", "/slow" -> Stub.after 3600. (Stub.reply "slow")
  | "GET", "/hang-up" -> Stub.hang_up
  | _, "/echo" -> Stub.reply ~headers:[ ("X-Method", r.meth); ("Content-Type", "text/plain") ] r.body
  | _ -> html ~status:404 "nothing here"

let () =
  let port = int_of_string Sys.argv.(1) in
  ignore (Stub.http ~port ~handler:answer ());
  Printf.printf "listening on %d\n%!" port;
  while true do Unix.sleep 3600 done
