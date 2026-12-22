module Html = Hunt_unit.Html

let all = Hunt_unit.Selector.all

let%fixture page () =
  Html.parse
    {|<!doctype html><html><head><title>Beds</title></head><body>
      <ul class="beds list"><li id=a data-n=1>Dune <b>rosemary</b> <button>Remove</button><li data-n=2>Oat &amp; rye <button disabled>Remove</button></ul>
      <p>One<p class=x>Two <a href="/two?x=1">more</a>
      <form><label>Your name * <input name=name></label><label for=c>Colour</label><select id=c><option value=r selected>Red<option>Green</select>
      <input type=submit value=Send><input placeholder=Search><br></form>
      <table><tr><td>1<td>2<tr><td>3<td>4</table></body></html>|}

let%test "what each selector finds" =
  let found sel = List.map (fun (e : Html.element) -> e.tag ^ ":" ^ Html.text e) (all (page ()) sel) in
  List.for_all (fun (sel, tags) -> found sel = tags)
    [ ("li", [ "li:Dune rosemary Remove"; "li:Oat & rye Remove" ]); ("ul.beds > li#a b", [ "b:rosemary" ]); ("ul b", [ "b:rosemary" ]);
      ("li[data-n='2']", [ "li:Oat & rye Remove" ]); ("p", [ "p:One"; "p:Two more" ]); ("p + p a[href^='/two']", [ "a:more" ]);
      ("p:not(.x)", [ "p:One" ]); ("p:has(a)", [ "p:Two more" ]); ("option", [ "option:Red"; "option:Green" ]); ("option:checked", [ "option:Red" ]);
      ("td:nth-child(2n)", [ "td:2"; "td:4" ]); ("tr:last-child td:first-child", [ "td:3" ]); ("b, a", [ "b:rosemary"; "a:more" ]);
      ("text=more", [ "a:more" ]); ("button text=Remove", [ "button:Remove"; "button:Remove" ]); ("li:has-text(\"rye\") button", [ "button:Remove" ]);
      ("li:has-text('rye') >> button:disabled", [ "button:Remove" ]); ("li nth=1", [ "li:Oat & rye Remove" ]); ("td nth=-1", [ "td:4" ]); ("text=Send", [ "input:" ]);
      ("li nth=0 >> text=Remove", [ "button:Remove" ]); ("li nth=9", []); (".nope", []) ]

let%test "controls by their label" =
  List.for_all (fun (label, attr) -> List.map (fun (e : Html.element) -> List.hd e.attrs) (all (page ()) ("label=" ^ label)) = [ attr ])
    [ ("Your name", ("name", "name")); ("Colour", ("id", "c")); ("Search", ("placeholder", "Search")) ]

let%fixture desk () =
  Html.parse
    {|<nav aria-label="Main"><a href="/orders">Orders</a> <a>No link</a></nav>
      <section class=drawer><h2>Cart</h2><button class=pay><img alt="Card"> Pay <span aria-hidden=true>&times;</span></button><button hidden>Off</button></section>
      <dialog aria-labelledby=t><b id=t>Delete it?</b><input type=submit value="Yes"><input type=submit><button aria-label="Close">x</button></dialog>
      <label for=m>Mail *</label><input id=m type=email><div role=alert>Gone</div><div role="button">Save all</div><a role=button href=/>Save</a>
      <table><caption>Orders</caption><tr><th>Name<th>Sum<tr><td>Ada<td>12</table>|}

let%test "by what it is and what it is called" =
  let found sel = List.map (fun (e : Html.element) -> e.tag ^ ":" ^ Html.text e) (all (desk ()) sel) in
  List.for_all (fun (sel, tags) -> found sel = tags)
    [ ("link=Orders", [ "a:Orders" ]); ("role=link", [ "a:Orders" ]); ("navigation=Main >> link=Orders", [ "a:Orders" ]); ("region=Cart >> button^=Card", [ "button:Pay ×" ]);
      ("button=Card Pay", [ "button:Pay ×" ]); (".pay button*=Pay", [ "button:Pay ×" ]); ("dialog=Delete it? >> button=Yes", [ "input:" ]); ("button=Submit", [ "input:" ]);
      ("button=Close", [ "button:x" ]); ("textbox=Mail", [ "input:" ]); ("role=alert", [ "div:Gone" ]); ("button=Save", [ "a:Save" ]); ("button^=Save", [ "div:Save all"; "a:Save" ]);
      ("button^=Save nth=-1", [ "a:Save" ]); ("table=Orders >> row=Ada 12", [ "tr:Ada12" ]); ("cell=12", [ "td:12" ]); ("text^=Del", [ "b:Delete it?" ]); ("text*=let", [ "b:Delete it?" ]);
      ("label^=Ma", [ "input:"; "nav:Orders No link" ]); ("a[href='/x button=Save']", []); ("heading=Cart", [ "h2:Cart" ]) ]

let%test "what comes nearest" =
  let near = Hunt_unit.Selector.nearest (desk ()) in
  near "link=Order" = {|each link there is: "Orders"|} && near "tab=One" = "there is no tab with a name" && near ".drawer h2 .x" = ".drawer h2 is there: <h2>Cart"

let%test "what is no selector" =
  List.for_all (fun s -> match all (page ()) s with _ -> false | exception Failure _ -> true) [ "a["; "a:hover"; ">"; "a:has-text(\"x"; "a >"; ".." ]

let%prop "reading any page and any selector ends" = fun (html : string) (sel : string) ->
  match all (Html.parse ("<p>" ^ html)) sel with _ -> true | exception Failure _ -> true
