(* ── reading the HTML a server rendered: scripts are text, and what is left open closes where a browser closes it ── *)

let unescape s =
  if not (String.contains s '&') then s
  else begin
    let b = Buffer.create (String.length s) and n = String.length s in
    let named = [ ("amp", "&"); ("quot", "\""); ("lt", "<"); ("gt", ">"); ("apos", "'"); ("nbsp", "\u{a0}"); ("times", "×"); ("hellip", "…");
                  ("ndash", "–"); ("mdash", "—"); ("middot", "·"); ("bull", "•"); ("copy", "©"); ("euro", "€"); ("laquo", "«"); ("raquo", "»"); ("larr", "←"); ("rarr", "→");
                  ("auml", "ä"); ("ouml", "ö"); ("uuml", "ü"); ("Auml", "Ä"); ("Ouml", "Ö"); ("Uuml", "Ü"); ("szlig", "ß"); ("eacute", "é") ] in
    let numeric e =
      let digits = String.sub e 1 (String.length e - 1) in
      let code = int_of_string_opt (if digits <> "" && (digits.[0] = 'x' || digits.[0] = 'X') then "0" ^ digits else digits) in
      Option.bind code (fun c -> if Uchar.is_valid c then Some (let u = Buffer.create 4 in Buffer.add_utf_8_uchar u (Uchar.of_int c); Buffer.contents u) else None)
    in
    let rec go i =
      if i < n then
        match s.[i] with
        | '&' -> (
          let entity =
            match String.index_from_opt s i ';' with
            | Some j when j - i > 1 && j - i <= 10 ->
              let e = String.sub s (i + 1) (j - i - 1) in
              Option.map (fun v -> (v, j + 1)) (if e.[0] = '#' then (if String.length e > 1 then numeric e else None) else List.assoc_opt e named)
            | _ -> None
          in
          match entity with Some (v, next) -> Buffer.add_string b v; go next | None -> Buffer.add_char b '&'; go (i + 1))
        | c -> Buffer.add_char b c; go (i + 1)
    in
    go 0;
    Buffer.contents b
  end
let%test "unescape leaves what is no entity" = unescape "a & b &nope; &#65;&#x42; &#; &" = "a & b &nope; AB &#; &"

type token = Open of string * (string * string) list | Close of string | Text of string

let is_space = function ' ' | '\n' | '\t' | '\r' | '\012' -> true | _ -> false

let tokens html =
  let n = String.length html in
  let rec skip p i = if i < n && p html.[i] then skip p (i + 1) else i in
  let word i = let j = skip (fun c -> not (is_space c || c = '>' || c = '=' || c = '/')) i in (String.lowercase_ascii (String.sub html i (j - i)), j) in
  let rec attrs i acc =
    let i = skip (fun c -> is_space c || c = '/') i in
    if i >= n then (List.rev acc, n)
    else if html.[i] = '>' then (List.rev acc, i + 1)
    else
      let name, j = word i in
      let j = if j = i then i + 1 else j in
      let k = skip is_space j in
      if k < n && html.[k] = '=' then
        let k = skip is_space (k + 1) in
        if k < n && (html.[k] = '"' || html.[k] = '\'') then
          let stop = Option.value (String.index_from_opt html (k + 1) html.[k]) ~default:n in
          attrs (min n (stop + 1)) ((name, unescape (String.sub html (k + 1) (stop - k - 1))) :: acc)
        else
          let stop = skip (fun c -> not (is_space c || c = '>')) k in
          attrs stop ((name, unescape (String.sub html k (stop - k))) :: acc)
      else attrs j ((name, "") :: acc)
  in
  let upto marker i = Option.value (Text.index_of ~from:i html marker) ~default:n in
  let after marker i = min n (upto marker i + String.length marker) in
  let raw from until acc = if until > from then Text (String.sub html from (until - from)) :: acc else acc in
  let text from until acc = if until > from then Text (unescape (String.sub html from (until - from))) :: acc else acc in
  (* [from]: where the text not yet taken begins *)
  let rec go from i acc =
    match if i < n then String.index_from_opt html i '<' else None with
    | None -> List.rev (text from n acc)
    | Some i when i + 3 < n && String.sub html i 4 = "<!--" -> let next = after "-->" (i + 4) in go next next (text from i acc)
    | Some i when i + 1 < n && html.[i + 1] = '!' -> let next = after ">" i in go next next (text from i acc)
    | Some i ->
      let closing = i + 1 < n && html.[i + 1] = '/' in
      let start = if closing then i + 2 else i + 1 in
      let name, j = if start < n && (match html.[start] with 'a' .. 'z' | 'A' .. 'Z' -> true | _ -> false) then word start else ("", i) in
      if name = "" then go from (i + 1) acc
      else
        let attrs, next = attrs j [] in
        let acc = text from i acc in
        if closing then go next next (Close name :: acc)
        else if name = "script" || name = "style" then begin
          let stop = upto ("</" ^ name) next in
          go stop stop (raw next stop (Open (name, attrs) :: acc))
        end
        else go next next (Open (name, attrs) :: acc)
  in
  go 0 0 []

(* ── the page as a tree ── *)

type element = { tag : string; attrs : (string * string) list; parent : element option; mutable children : node list }
and node = Element of element | Words of string

let void = [ "area"; "base"; "br"; "col"; "embed"; "hr"; "img"; "input"; "link"; "meta"; "source"; "track"; "wbr" ]

let blocks =
  [ "address"; "article"; "aside"; "blockquote"; "div"; "dl"; "fieldset"; "footer"; "form"; "h1"; "h2"; "h3"; "h4"; "h5"; "h6"; "header"; "hr"; "main";
    "nav"; "ol"; "p"; "pre"; "section"; "table"; "ul" ]

(* what an opening tag ends, and what keeps it from looking further up *)
let ends = function
  | "li" -> ([ "li" ], [ "ul"; "ol" ])
  | "dt" | "dd" -> ([ "dt"; "dd" ], [ "dl" ])
  | "option" | "optgroup" -> ([ "option" ], [ "select" ])
  | "tr" -> ([ "tr"; "td"; "th" ], [ "table" ])
  | "td" | "th" -> ([ "td"; "th" ], [ "tr"; "table" ])
  | "tbody" | "thead" | "tfoot" -> ([ "tbody"; "thead"; "tfoot"; "tr"; "td"; "th" ], [ "table" ])
  | t when List.mem t blocks -> ([ "p" ], [ "button"; "td"; "th"; "table"; "body"; "li"; "div" ])
  | _ -> ([], [])

let parse html =
  let document = { tag = "#document"; attrs = []; parent = None; children = [] } in
  let add parent node = parent.children <- node :: parent.children in
  let close_for name at =
    let closed, stop = ends name in
    let rec up at last = if List.mem at.tag stop then last else match at.parent with None -> last | Some p -> up p (if List.mem at.tag closed then p else last) in
    if closed = [] then at else up at at
  in
  let rec close name at = if at.tag = name then at.parent else Option.bind at.parent (close name) in
  let step at = function
    | Text s -> add at (Words s); at
    | Open (tag, attrs) ->
      let at = close_for tag at in
      let e = { tag; attrs; parent = Some at; children = [] } in
      add at (Element e);
      if List.mem tag void then at else e
    | Close name -> Option.value (close name at) ~default:at
  in
  ignore (List.fold_left step document (tokens html));
  let rec order e = e.children <- List.rev e.children; List.iter (function Element c -> order c | Words _ -> ()) e.children in
  order document;
  document

let elements e = List.filter_map (function Element c -> Some c | Words _ -> None) e.children

let inside e =
  let rec go acc e = List.fold_left (fun acc c -> go (c :: acc) c) acc (elements e) in
  List.rev (go [] e)

let siblings e = match e.parent with Some p -> elements p | None -> [ e ]
let rec is_inside e outer = match e.parent with Some p -> p == outer || is_inside p outer | None -> false
let squash s = String.concat " " (List.filter (( <> ) "") (String.split_on_char ' ' (String.map (fun c -> if is_space c then ' ' else c) s)))

let text_without skipped e =
  let b = Buffer.create 64 in
  let rec go e = List.iter (function Words s -> Buffer.add_string b s | Element c -> if not (List.mem c.tag skipped) then go c) e.children in
  go e;
  squash (Buffer.contents b)

let text = text_without [ "script"; "style" ]

(* without the mark of a required field, or what a select inside offers *)
let label e =
  let t = text_without [ "select"; "textarea"; "script" ] e in
  if String.ends_with ~suffix:"*" t then squash (String.sub t 0 (String.length t - 1)) else t

(* What a screen reader says of its contents: a picture by what stands for it, and nothing that is hidden from it. Cells and
   blocks are words of their own. *)
let spoken e =
  let b = Buffer.create 64 in
  let has a v (e : element) = List.assoc_opt a e.attrs = Some v in
  let rec go e =
    List.iter
      (function
        | Words s -> Buffer.add_string b s
        | Element c when List.mem c.tag [ "script"; "style"; "select"; "textarea" ] || has "aria-hidden" "true" c || List.mem_assoc "hidden" c.attrs -> ()
        | Element c -> (
          match List.assoc_opt "aria-label" c.attrs, List.assoc_opt "alt" c.attrs with
          | Some s, _ | None, Some s -> Buffer.add_string b (" " ^ s ^ " ")
          | None, None ->
            let apart = List.mem c.tag [ "td"; "th"; "li"; "br"; "dt"; "dd" ] || List.mem c.tag blocks in
            if apart then Buffer.add_char b ' ';
            go c;
            if apart then Buffer.add_char b ' '))
      e.children
  in
  go e;
  squash (Buffer.contents b)

let show e =
  let attrs = String.concat "" (List.map (fun (k, v) -> if v = "" then " " ^ k else Printf.sprintf " %s=%S" k v) e.attrs) in
  let t = text e in
  Printf.sprintf "<%s%s>%s" e.tag attrs (if String.length t > 100 then String.sub t 0 97 ^ "..." else t)

(* ── forms ── *)

type form = { action : string option; meth : string; fields : string list; hidden : (string * string) list }

let hidden_of tokens =
  List.filter_map
    (function
      | Open ("input", attrs) -> (
        match List.assoc_opt "type" attrs, List.assoc_opt "name" attrs with
        | Some ty, Some name when String.lowercase_ascii ty = "hidden" -> Some (name, Option.value (List.assoc_opt "value" attrs) ~default:"")
        | _ -> None)
      | _ -> None)
    tokens

(* in the order of the text, not by the tree: a form may be left open, or begin in one cell of a table and end in another *)
let forms html =
  let close attrs inside =
    let inside = List.rev inside in
    let control = function Open (("input" | "select" | "textarea" | "button"), attrs) -> List.assoc_opt "name" attrs | _ -> None in
    { action = (match List.assoc_opt "action" attrs with Some "" | None -> None | a -> a);
      meth = String.uppercase_ascii (Option.value (List.assoc_opt "method" attrs) ~default:"get");
      fields = List.filter_map control inside;
      hidden = hidden_of inside }
  in
  let rec go current acc = function
    | [] -> List.rev (match current with Some (f, inside) -> close f inside :: acc | None -> acc)
    | t :: rest -> (
      match t, current with
      | Open ("form", attrs), None -> go (Some (attrs, [])) acc rest
      | Close "form", Some (f, inside) -> go None (close f inside :: acc) rest
      | _, Some (f, inside) -> go (Some (f, t :: inside)) acc rest
      | _, None -> go None acc rest)
  in
  go None [] (tokens html)

let hidden html = hidden_of (tokens html)
let%test_unit "the forms of a page" =
  let page =
    {|<p>a < b</p><!-- <form action="/no"> --><script>"<form action='/no'>"</script>
      <form action="/search"><input name=q></form>
      <FORM method=post action="/items?a=1&amp;b=2">
        <input type="hidden" name="_token" value="a&quot;b&#39;c"><input value='7' name='rev' type='hidden' />
        <textarea name="note"></textarea><select name=kind></select><button>Go</button>
      </FORM>|}
  in
  Hunt_unit.check_eq "forms" ~got:(forms page)
    ~expected:
      [ { action = Some "/search"; meth = "GET"; fields = [ "q" ]; hidden = [] };
        { action = Some "/items?a=1&b=2"; meth = "POST"; fields = [ "_token"; "rev"; "note"; "kind" ];
          hidden = [ ("_token", "a\"b'c"); ("rev", "7") ] } ];
  Hunt_unit.check_eq "hidden" ~expected:[ ("_token", "a\"b'c"); ("rev", "7") ] ~got:(hidden page)
let%prop "scanning is total" = fun (s : string) -> ignore (forms ("<" ^ s)); true
