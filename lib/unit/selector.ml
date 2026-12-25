type simple =
  | Tag of string
  | Id of string
  | Class of string
  | Attr of string * (char * string) option  (* =, ~, |, ^, $, * *)
  | Not of complex list
  | Is of complex list
  | Has of complex list
  | Has_text of string
  | Nth of { from_end : bool; same_tag : bool; a : int; b : int }
  | Holds of (Html.element -> bool)

(* the last compound first, each with what ties it to the one before *)
and complex = (char * simple list) list

type named = { by : string; how : char; (* = ^ * *) name : string }
type stage = { css : complex list; named : named option; nth : int option }

let fail fmt = Printf.ksprintf failwith fmt

(* ── reading CSS ── *)

let is_name = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '\128' .. '\255' -> true | _ -> false
let is_space = Html.is_space

let parse_css whole =
  let n = String.length whole and i = ref 0 in
  let bad () = fail "not a selector: %S" whole in
  let peek () = if !i < n then whole.[!i] else '\000' in
  let next () = let c = peek () in incr i; c in
  let eat c = if next () <> c then bad () in
  let spaces () = while is_space (peek ()) do incr i done in
  let name () =
    let b = Buffer.create 16 in
    let rec go () = if peek () = '\\' && !i + 1 < n then (incr i; Buffer.add_char b (next ()); go ()) else if is_name (peek ()) then (Buffer.add_char b (next ()); go ()) in
    go ();
    if Buffer.length b = 0 then bad () else Buffer.contents b
  in
  let quoted_or_name () =
    match peek () with
    | ('"' | '\'') as q ->
      incr i;
      let b = Buffer.create 16 in
      let rec go () = match next () with '\000' -> bad () | c when c = q -> () | '\\' -> Buffer.add_char b (next ()); go () | c -> Buffer.add_char b c; go () in
      go ();
      Buffer.contents b
    | _ -> name ()
  in
  let argument () =
    let from = !i in
    let depth = ref 1 in
    while !depth > 0 do match next () with '(' -> incr depth | ')' -> decr depth | '\000' -> bad () | _ -> () done;
    String.trim (String.sub whole from (!i - 1 - from))
  in
  let formula s =
    let s = String.concat "" (String.split_on_char ' ' s) in
    match s, String.index_opt s 'n' with
    | "odd", _ -> (2, 1)
    | "even", _ -> (2, 0)
    | _, None -> (0, Option.value (int_of_string_opt s) ~default:0)
    | _, Some at ->
      let number d = function "" | "+" -> d | "-" -> -1 | s -> Option.value (int_of_string_opt s) ~default:0 in
      (number 1 (String.sub s 0 at), number 0 (String.sub s (at + 1) (String.length s - at - 1)))
  in
  let rec complexes () =
    let one = complex [] ' ' in
    spaces ();
    if peek () = ',' then (incr i; one :: complexes ()) else [ one ]
  and complex acc tie =
    spaces ();
    let acc = (tie, compound []) :: acc in
    let spaced = is_space (peek ()) in
    spaces ();
    match peek () with
    | ('>' | '+' | '~') as c -> incr i; complex acc c
    | '\000' | ',' | ')' -> acc
    | _ when spaced -> complex acc ' '
    | _ -> bad ()
  and compound acc =
    match peek () with
    | '*' -> incr i; compound (Holds (fun _ -> true) :: acc)
    | '#' -> incr i; let n = name () in compound (Id n :: acc)
    | '.' -> incr i; let n = name () in compound (Class n :: acc)
    | '[' -> incr i; let a = attribute () in compound (a :: acc)
    | ':' -> incr i; let p = pseudo () in compound (p :: acc)
    | c when is_name c || c = '\\' -> let n = name () in compound (Tag (String.lowercase_ascii n) :: acc)
    | _ -> if acc = [] then bad () else List.rev acc
  and attribute () =
    spaces ();
    let key = String.lowercase_ascii (name ()) in
    spaces ();
    match next () with
    | ']' -> Attr (key, None)
    | c ->
      if c <> '=' then eat '=';
      spaces ();
      let v = quoted_or_name () in
      spaces ();
      eat ']';
      Attr (key, Some (c, v))
  and nested () = let from = !i in ignore from; let l = complexes () in spaces (); eat ')'; l
  and pseudo () =
    let has a (e : Html.element) = List.mem_assoc a e.attrs in
    let called = peek () = ':' in
    if called then bad ();
    let what = String.lowercase_ascii (name ()) in
    let nth from_end same_tag = eat '('; let a, b = formula (argument ()) in Nth { from_end; same_tag; a; b } in
    let one from_end same_tag = Nth { from_end; same_tag; a = 0; b = 1 } in
    match what with
    | "not" -> eat '('; Not (nested ())
    | "is" | "where" -> eat '('; Is (nested ())
    | "has" -> eat '('; Has (nested ())
    | "has-text" -> eat '('; spaces (); let t = quoted_or_name () in spaces (); eat ')'; Has_text (Html.squash t)
    | "first-child" -> one false false
    | "last-child" -> one true false
    | "first-of-type" -> one false true
    | "last-of-type" -> one true true
    | "nth-child" -> nth false false
    | "nth-last-child" -> nth true false
    | "nth-of-type" -> nth false true
    | "nth-last-of-type" -> nth true true
    | "only-child" -> Holds (fun e -> Html.siblings e = [ e ])
    | "empty" -> Holds (fun e -> e.children = [])
    | "root" -> Holds (fun e -> e.tag = "html")
    | "checked" -> Holds (fun e -> has "checked" e || has "selected" e)
    | "disabled" -> Holds (has "disabled")
    | "enabled" -> Holds (fun e -> not (has "disabled" e))
    | "required" -> Holds (has "required")
    | _ -> fail ":%s in %S: a response is HTML and nothing more; what depends on a browser belongs in a browser test" what whole
  in
  let l = complexes () in
  if !i < n then bad () else l

(* ── matching ── *)

let rec holds (e : Html.element) = function
  | Tag t -> e.tag = t
  | Id v -> List.assoc_opt "id" e.attrs = Some v
  | Class c -> List.mem c (String.split_on_char ' ' (Html.squash (Option.value (List.assoc_opt "class" e.attrs) ~default:"")))
  | Attr (k, None) -> List.mem_assoc k e.attrs
  | Attr (k, Some (op, v)) -> (
    match List.assoc_opt k e.attrs, op with
    | None, _ -> false
    | Some a, '=' -> a = v
    | Some a, '^' -> v <> "" && String.starts_with ~prefix:v a
    | Some a, '$' -> v <> "" && String.ends_with ~suffix:v a
    | Some a, '*' -> v <> "" && Text.contains a v
    | Some a, '~' -> List.mem v (String.split_on_char ' ' (Html.squash a))
    | Some a, _ -> a = v || String.starts_with ~prefix:(v ^ "-") a)
  | Not l -> not (List.exists (matches e) l)
  | Is l -> List.exists (matches e) l
  | Has l -> List.exists (fun e -> List.exists (matches e) l) (Html.inside e)
  | Has_text t -> Text.contains (Html.text e) t
  | Holds f -> f e
  | Nth { from_end; same_tag; a; b } ->
    let all = List.filter (fun (s : Html.element) -> (not same_tag) || s.tag = e.tag) (Html.siblings e) in
    let all = if from_end then List.rev all else all in
    let rec at i = function x :: _ when x == e -> i | _ :: l -> at (i + 1) l | [] -> 0 in
    let k = at 1 all - b in
    if a = 0 then k = 0 else k mod a = 0 && k / a >= 0

and matches e : complex -> bool = function
  | [] -> true
  | (tie, compound) :: before -> List.for_all (holds e) compound && (before = [] || tied e tie before)

and tied e tie before =
  let rec up (e : Html.element) = match e.parent with Some p -> matches p before || up p | None -> false in
  let rec earlier last = function x :: _ when x == e -> last | x :: l -> earlier (x :: last) l | [] -> [] in
  match tie with
  | ' ' -> up e
  | '>' -> ( match e.parent with Some p -> matches p before | None -> false)
  | '+' -> ( match earlier [] (Html.siblings e) with x :: _ -> matches x before | [] -> false)
  | _ -> List.exists (fun x -> matches x before) (earlier [] (Html.siblings e))

(* ── hunt's own part ── *)

(* the elements that have a role without saying so; an element that says so may be any *)
let roles =
  [ ("button", "button,summary,input[type=button],input[type=submit],input[type=reset],input[type=image]"); ("link", "a[href],area[href]");
    ("heading", "h1,h2,h3,h4,h5,h6");
    ("textbox", "textarea,input:not([type]),input[type=text],input[type=email],input[type=tel],input[type=url],input[type=password]");
    ("searchbox", "input[type=search]"); ("checkbox", "input[type=checkbox]"); ("radio", "input[type=radio]"); ("slider", "input[type=range]");
    ("spinbutton", "input[type=number]"); ("combobox", "select:not([multiple]),input[list]"); ("listbox", "select[multiple]"); ("option", "option");
    ("list", "ul,ol"); ("listitem", "li"); ("table", "table"); ("row", "tr"); ("cell", "td"); ("columnheader", "th"); ("dialog", "dialog");
    ("navigation", "nav"); ("main", "main"); ("region", "section"); ("article", "article"); ("form", "form"); ("banner", "header");
    ("contentinfo", "footer"); ("complementary", "aside"); ("group", "fieldset,details"); ("img", "img"); ("figure", "figure"); ("separator", "hr");
    ("progressbar", "progress"); ("meter", "meter"); ("status", "output") ]
  @ List.map (fun role -> (role, ""))
      [ "alert"; "alertdialog"; "tab"; "tablist"; "tabpanel"; "menu"; "menubar"; "menuitem"; "menuitemcheckbox"; "menuitemradio"; "radiogroup"; "switch";
        "toolbar"; "tooltip"; "tree"; "treeitem"; "grid"; "gridcell"; "log"; "feed"; "search"; "rowheader" ]

(* whose contents are more than its name; it goes by its heading *)
let holds_others =
  [ "dialog"; "alertdialog"; "region"; "article"; "form"; "main"; "navigation"; "banner"; "contentinfo"; "complementary"; "group"; "table"; "list"; "figure";
    "tabpanel"; "tablist"; "menu"; "menubar"; "radiogroup"; "toolbar"; "tree"; "grid"; "listbox"; "log"; "feed"; "search" ]

let engines = [ "text"; "label"; "role" ] @ List.map fst roles

(* where a name begins, outside of brackets: "li:has-text(\"a\") button=Save" *)
let find_engine s =
  let n = String.length s in
  let at i =
    let rec word j = if j < n && (match s.[j] with 'a' .. 'z' -> true | _ -> false) then word (j + 1) else j in
    let j = word i in
    let how, k = if j < n && (s.[j] = '^' || s.[j] = '*') then (s.[j], j + 1) else ('=', j) in
    if k < n && s.[k] = '=' && List.mem (String.sub s i (j - i)) engines then
      Some (String.sub s 0 i, { by = String.sub s i (j - i); how; name = Html.squash (String.sub s (k + 1) (n - k - 1)) })
    else None
  in
  let rec go i depth quote =
    if i >= n then None
    else
      match s.[i], quote with
      | c, Some q -> go (i + 1) depth (if c = q then None else quote)
      | (('"' | '\'') as c), None when depth > 0 -> go (i + 1) depth (Some c)
      | ('(' | '['), None -> go (i + 1) (depth + 1) None
      | (')' | ']'), None -> go (i + 1) (depth - 1) None
      | _ when depth = 0 && (i = 0 || is_space s.[i - 1]) -> ( match at i with None -> go (i + 1) depth None | found -> found)
      | _ -> go (i + 1) depth None
  in
  go 0 0 None

(* "nth=2" at the end *)
let split_nth s =
  let t = String.trim s in
  let from = match String.rindex_from_opt t (max 0 (String.length t - 1)) ' ' with Some i -> i + 1 | None | (exception Invalid_argument _) -> 0 in
  let last = String.sub t from (String.length t - from) in
  let number = if String.starts_with ~prefix:"nth=" last then int_of_string_opt (String.sub last 4 (String.length last - 4)) else None in
  if number = None then (s, None) else (String.sub t 0 from, number)

let stage s =
  let s, nth = split_nth s in
  let css, named = match find_engine s with Some (css, named) -> (css, Some named) | None -> (s, None) in
  { css = (if String.trim css = "" then [] else parse_css (String.trim css)); named; nth }

let stages s =
  let rec split s = match Text.index_of s " >> " with
    | Some i -> String.sub s 0 i :: split (String.sub s (i + 4) (String.length s - i - 4))
    | None -> [ s ]
  in
  List.map stage (split s)

let fits { how; name; _ } text =
  match how with '^' -> String.starts_with ~prefix:name text | '*' -> Text.contains text name | _ -> text = name

let by_text named root =
  let has (e : Html.element) =
    (not (List.mem e.tag [ "script"; "style"; "head"; "title"; "#document"; "html" ]))
    && (fits named (Html.text e)
        || (e.tag = "input" && List.mem (List.assoc_opt "type" e.attrs) [ Some "submit"; Some "button" ] && fits named (Option.value (List.assoc_opt "value" e.attrs) ~default:"")))
  in
  let all = List.filter has (root :: Html.inside root) in
  (* the innermost *)
  List.filter (fun e -> not (List.exists (fun o -> o != e && Html.is_inside o e) all)) all

let labels (document : Html.element) = List.filter (fun (e : Html.element) -> e.tag = "label") (Html.inside document)

let labelled (document : Html.element) (l : Html.element) =
  match List.assoc_opt "for" l.attrs with
  | Some id -> List.find_opt (fun (e : Html.element) -> List.assoc_opt "id" e.attrs = Some id) (Html.inside document)
  | None -> List.find_opt (fun (e : Html.element) -> List.mem e.tag [ "input"; "select"; "textarea"; "button"; "output"; "meter"; "progress" ]) (Html.inside l)

(* what aria-labelledby points to says *)
let pointed (document : Html.element) (e : Html.element) =
  match List.assoc_opt "aria-labelledby" e.attrs with
  | None -> None
  | Some ids ->
    let says id = List.find_opt (fun (e : Html.element) -> List.assoc_opt "id" e.attrs = Some id) (Html.inside document) |> Option.map Html.text in
    ( match List.filter_map says (String.split_on_char ' ' (Html.squash ids)) with [] -> None | l -> Some (String.concat " " l))

let by_label document named root =
  let all = root :: Html.inside root in
  let own (e : Html.element) =
    List.exists (fun a -> match List.assoc_opt a e.attrs with Some v -> fits named v | None -> false) [ "aria-label"; "placeholder" ]
    || match pointed document e with Some v -> fits named v | None -> false
  in
  let found = List.filter_map (fun (e : Html.element) -> if e.tag = "label" && fits named (Html.label e) then labelled document e else None) all in
  found @ List.filter (fun e -> own e && not (List.memq e found)) all

(* ── roles ── *)

let implied = lazy (List.filter_map (fun (role, css) -> if css = "" then None else Some (role, parse_css css)) roles)

let has_role role (e : Html.element) =
  match List.assoc_opt "role" e.attrs with
  | Some own when Html.squash own <> "" -> List.hd (String.split_on_char ' ' (Html.squash own)) = role
  | _ -> ( match List.assoc_opt role (Lazy.force implied) with Some css -> List.exists (matches e) css | None -> false)

(* the name a screen reader would say; labels are looked for once *)
let name_of document role =
  let labels = lazy (List.filter_map (fun l -> Option.map (fun e -> (e, Html.label l)) (labelled document l)) (labels document)) in
  fun (e : Html.element) ->
    let attr a = match List.assoc_opt a e.attrs with Some v when Html.squash v <> "" -> Some (Html.squash v) | _ -> None in
    let first tags = List.find_opt (fun (c : Html.element) -> List.mem c.tag tags) (Html.inside e) |> Option.map Html.text in
    let contents () =
      if List.mem role holds_others then first [ "legend"; "caption"; "figcaption"; "summary"; "h1"; "h2"; "h3"; "h4"; "h5"; "h6" ]
      else match Html.spoken e with "" -> None | t -> Some t
    in
    let button () = if e.tag <> "input" || role <> "button" then None else match attr "value", List.assoc_opt "type" e.attrs with
      | None, Some "submit" -> Some "Submit" | None, Some "reset" -> Some "Reset" | v, _ -> v in
    List.find_map (fun f -> f ())
      [ (fun () -> pointed document e); (fun () -> attr "aria-label"); (fun () -> List.assq_opt e (Lazy.force labels)); button; (fun () -> attr "alt");
        contents; (fun () -> attr "title"); (fun () -> attr "placeholder") ]
    |> Option.value ~default:""

let by_role document role named root =
  let name = name_of document role in
  List.filter (fun e -> has_role role e && match named with None -> true | Some n -> fits n (name e)) (root :: Html.inside root)

let all document selector =
  let step roots { css; named; nth } =
    let found =
      match css with
      | [] -> roots
      | css -> List.filter (fun e -> List.exists (matches e) css && List.exists (fun r -> r == document || Html.is_inside e r) roots) (Html.inside document)
    in
    let found =
      match named with
      | None -> found
      | Some n ->
        let look = match n.by with
          | "text" -> by_text n | "label" -> by_label document n | "role" -> by_role document n.name None | role -> by_role document role (Some n) in
        List.concat_map look found |> List.fold_left (fun l e -> if List.memq e l then l else e :: l) [] |> List.rev
    in
    match nth with
    | None -> found
    | Some n -> Option.to_list (let n = if n < 0 then List.length found + n else n in if n < 0 then None else List.nth_opt found n)
  in
  List.fold_left step [ document ] (stages selector)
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
let%test "what is no selector" =
  List.for_all (fun s -> match all (page ()) s with _ -> false | exception Failure _ -> true) [ "a["; "a:hover"; ">"; "a:has-text(\"x"; "a >"; ".." ]
let%prop "reading any page and any selector ends" = fun (html : string) (sel : string) ->
  match all (Html.parse ("<p>" ^ html)) sel with _ -> true | exception Failure _ -> true

(* ── when nothing matches ── *)

let clip s = if String.length s <= 200 then s else String.sub s 0 197 ^ "..."

(* those there are with the role that was asked for *)
let others document selector =
  match List.rev (stages selector) with
  | { named = Some { by; _ }; _ } :: _ when by <> "text" && by <> "label" && by <> "role" -> (
    let name = name_of document by in
    match List.filter (( <> ) "") (List.map name (by_role document by None document)) with
    | [] -> Some (Printf.sprintf "there is no %s with a name" by)
    | l -> Some (Printf.sprintf "each %s there is: %s" by (String.concat ", " (List.filteri (fun i _ -> i < 12) (List.map (Printf.sprintf "%S") l)))))
  | _ -> None

(* or as much of the selector as finds something *)
let nearest document selector =
  let rec shorter s =
    match String.rindex_opt (String.trim s) ' ' with
    | None -> None
    | Some i -> ( let s = String.trim (String.sub s 0 i) in match all document s with [] | (exception Failure _) -> shorter s | found -> Some (s, found))
  in
  match others document selector with
  | Some s -> s
  | None -> (
    match shorter selector with
    | Some (s, found) -> Printf.sprintf "%s is there: %s" s (Html.show (List.hd found))
    | None -> "the page says: " ^ clip (Html.text document))
let%test "what comes nearest" =
  let near = nearest (desk ()) in
  near "link=Order" = {|each link there is: "Orders"|} && near "tab=One" = "there is no tab with a name" && near ".drawer h2 .x" = ".drawer h2 is there: <h2>Cart"
