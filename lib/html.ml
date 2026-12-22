module Text = Hunt_unit.Text

(* ── a tag scanner: enough HTML to read the forms of a page a server rendered ── *)

let unescape s =
  if not (String.contains s '&') then s
  else begin
    let b = Buffer.create (String.length s) and n = String.length s in
    let named = [ ("amp", "&"); ("quot", "\""); ("lt", "<"); ("gt", ">"); ("apos", "'"); ("nbsp", "\u{a0}") ] in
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

type tag = { name : string; attrs : (string * string) list }

let is_space = function ' ' | '\n' | '\t' | '\r' | '\012' -> true | _ -> false

let tags html =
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
  let past marker i = match Text.index_of ~from:i html marker with Some j -> j + String.length marker | None -> n in
  let rec go i acc =
    match if i < n then String.index_from_opt html i '<' else None with
    | None -> List.rev acc
    | Some i when i + 3 < n && String.sub html i 4 = "<!--" -> go (past "-->" (i + 4)) acc
    | Some i ->
      let closing = i + 1 < n && html.[i + 1] = '/' in
      let name, j = word (if closing then i + 2 else i + 1) in
      if name = "" then go (i + 1) acc
      else
        let attrs, next = attrs j [] in
        let next = if closing || (name <> "script" && name <> "style") then next else past ("</" ^ name) next in
        go next ({ name = (if closing then "/" ^ name else name); attrs } :: acc)
  in
  go 0 []

(* ── forms ── *)

type form = { action : string option; meth : string; fields : string list; hidden : (string * string) list }

let hidden_of tags =
  List.filter_map
    (fun t ->
      match List.assoc_opt "type" t.attrs, List.assoc_opt "name" t.attrs with
      | Some ty, Some name when t.name = "input" && String.lowercase_ascii ty = "hidden" ->
        Some (name, Option.value (List.assoc_opt "value" t.attrs) ~default:"")
      | _ -> None)
    tags

let forms html =
  let close (f : tag) inside =
    let inside = List.rev inside in
    { action = (match List.assoc_opt "action" f.attrs with Some "" | None -> None | a -> a);
      meth = String.uppercase_ascii (Option.value (List.assoc_opt "method" f.attrs) ~default:"get");
      fields = List.filter_map (fun t -> if List.mem t.name [ "input"; "select"; "textarea"; "button" ] then List.assoc_opt "name" t.attrs else None) inside;
      hidden = hidden_of inside }
  in
  let rec go current acc = function
    | [] -> List.rev (match current with Some (f, inside) -> close f inside :: acc | None -> acc)
    | t :: rest -> (
      match t.name, current with
      | "form", None -> go (Some (t, [])) acc rest
      | "/form", Some (f, inside) -> go None (close f inside :: acc) rest
      | _, Some (f, inside) -> go (Some (f, t :: inside)) acc rest
      | _, None -> go None acc rest)
  in
  go None [] (tags html)

let hidden html = hidden_of (tags html)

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

let%test "unescape leaves what is no entity" = unescape "a & b &nope; &#65;&#x42; &#; &" = "a & b &nope; AB &#; &"
let%prop "scanning is total" = fun (s : string) -> ignore (forms ("<" ^ s)); true
