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

type stage = { css : complex list; named : [ `Text of string | `Label of string ] option; nth : int option }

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
    | Some a, '*' -> v <> "" && Hunt_unit.contains a v
    | Some a, '~' -> List.mem v (String.split_on_char ' ' (Html.squash a))
    | Some a, _ -> a = v || String.starts_with ~prefix:(v ^ "-") a)
  | Not l -> not (List.exists (matches e) l)
  | Is l -> List.exists (matches e) l
  | Has l -> List.exists (fun e -> List.exists (matches e) l) (Html.inside e)
  | Has_text t -> Hunt_unit.contains (Html.text e) t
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

let nth_suffix = lazy (Re.compile (Re.Pcre.re {|(?:^|\s+)nth=(-?\d+)\s*$|}))
let engine = lazy (Re.compile (Re.Pcre.re {|(?:^|\s+)(text|label)=|}))

let stage s =
  let s, nth =
    match Re.exec_opt (Lazy.force nth_suffix) s with
    | Some g -> (String.sub s 0 (Re.Group.start g 0), Some (int_of_string (Re.Group.get g 1)))
    | None -> (s, None)
  in
  let css, named =
    match Re.exec_opt (Lazy.force engine) s with
    | Some g ->
      let value = Html.squash (String.sub s (Re.Group.stop g 0) (String.length s - Re.Group.stop g 0)) in
      (String.sub s 0 (Re.Group.start g 0), Some (if Re.Group.get g 1 = "text" then `Text value else `Label value))
    | None -> (s, None)
  in
  { css = (if String.trim css = "" then [] else parse_css (String.trim css)); named; nth }

let stages s =
  let rec split s = match Hunt_unit.Text.index_of s " >> " with
    | Some i -> String.sub s 0 i :: split (String.sub s (i + 4) (String.length s - i - 4))
    | None -> [ s ]
  in
  List.map stage (split s)

let by_text root text =
  let has (e : Html.element) =
    (not (List.mem e.tag [ "script"; "style"; "head"; "title"; "#document" ]))
    && (Html.text e = text || (e.tag = "input" && List.mem (List.assoc_opt "type" e.attrs) [ Some "submit"; Some "button" ] && List.assoc_opt "value" e.attrs = Some text))
  in
  let all = List.filter has (root :: Html.inside root) in
  (* the innermost *)
  List.filter (fun e -> not (List.exists (fun o -> o != e && Html.is_inside o e) all)) all

let by_label (document : Html.element) root text =
  let all = root :: Html.inside root in
  let control (l : Html.element) =
    match List.assoc_opt "for" l.attrs with
    | Some id -> List.find_opt (fun (e : Html.element) -> List.assoc_opt "id" e.attrs = Some id) (Html.inside document)
    | None -> List.find_opt (fun (e : Html.element) -> List.mem e.tag [ "input"; "select"; "textarea"; "button"; "output"; "meter"; "progress" ]) (Html.inside l)
  in
  let named (e : Html.element) = List.exists (fun a -> List.assoc_opt a e.attrs = Some text) [ "aria-label"; "placeholder" ] in
  let labelled = List.filter_map (fun (e : Html.element) -> if e.tag = "label" && Html.label e = text then control e else None) all in
  labelled @ List.filter (fun e -> named e && not (List.memq e labelled)) all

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
        List.concat_map (fun r -> match n with `Text t -> by_text r t | `Label t -> by_label document r t) found
        |> List.fold_left (fun l e -> if List.memq e l then l else e :: l) [] |> List.rev
    in
    match nth with
    | None -> found
    | Some n -> Option.to_list (let n = if n < 0 then List.length found + n else n in if n < 0 then None else List.nth_opt found n)
  in
  List.fold_left step [ document ] (stages selector)

(* ── tests ── *)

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

let%test "what is no selector" =
  List.for_all (fun s -> match all (page ()) s with _ -> false | exception Failure _ -> true) [ "a["; "a:hover"; ">"; "a:has-text(\"x"; "a >"; ".." ]

let%prop "reading any page and any selector ends" = fun (html : string) (sel : string) ->
  match all (Html.parse ("<p>" ^ html)) sel with _ -> true | exception Failure _ -> true
