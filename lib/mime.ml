type attachment = { filename : string; content_type : string; data : string }
type t = { text : string; html : string; attachments : attachment list }

let small = String.lowercase_ascii

(* ── decoding ── *)

let base64 s =
  let clean = String.concat "" (List.map String.trim (String.split_on_char '\n' s)) in
  match Base64.decode ~pad:false clean with Ok d -> d | Error _ -> s

let hex s i = if i + 1 < String.length s then int_of_string_opt ("0x" ^ String.sub s i 2) else None

(* =C3=BC; in a body a = at the end of a line joins it to the next, in a header _ is a space *)
let quoted ?(header = false) s =
  let b = Buffer.create (String.length s) and n = String.length s in
  let rec go i =
    if i < n then
      match s.[i], hex s (i + 1) with
      | '=', Some c -> Buffer.add_char b (Char.chr c); go (i + 3)
      | '=', None when i + 1 < n && s.[i + 1] = '\n' -> go (i + 2)
      | '_', _ when header -> Buffer.add_char b ' '; go (i + 1)
      | c, _ -> Buffer.add_char b c; go (i + 1)
  in
  go 0;
  Buffer.contents b

let percent s =
  let b = Buffer.create (String.length s) and n = String.length s in
  let rec go i = if i < n then match s.[i], hex s (i + 1) with '%', Some c -> Buffer.add_char b (Char.chr c); go (i + 3) | c, _ -> Buffer.add_char b c; go (i + 1) in
  go 0;
  Buffer.contents b

let utf8 charset s =
  match small charset with
  | "iso-8859-1" | "latin1" | "windows-1252" | "iso-8859-15" ->
    let b = Buffer.create (String.length s) in
    String.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_char c)) s;
    Buffer.contents b
  | _ -> s

let words s =
  let re = Re.compile Re.(seq [ str "=?"; group (rep1 (compl [ char '?' ])); char '?'; group (set "bBqQ"); char '?'; group (rep (compl [ char '?' ])); str "?=" ]) in
  let word g =
    let s = Re.Group.get g 3 in
    utf8 (Re.Group.get g 1) (if small (Re.Group.get g 2) = "b" then base64 s else quoted ~header:true s)
  in
  (* white space between two of them only keeps the lines short *)
  let rec join = function
    | `Delim a :: `Text gap :: (`Delim _ :: _ as rest) when String.trim gap = "" -> word a :: join rest
    | `Delim a :: rest -> word a :: join rest
    | `Text t :: rest -> t :: join rest
    | [] -> []
  in
  String.concat "" (join (Re.split_full re s))

(* ── a header with parameters: multipart/mixed; boundary="x" ── *)

(* on every ; outside of quotes *)
let fields s =
  let b = Buffer.create 32 and out = ref [] and inside = ref false in
  let cut () = out := String.trim (Buffer.contents b) :: !out; Buffer.clear b in
  String.iter (function '"' -> inside := not !inside | ';' when not !inside -> cut () | c -> Buffer.add_char b c) s;
  cut ();
  List.rev !out

let parameters = List.filter_map (fun f -> Option.map (fun i -> (small (String.trim (String.sub f 0 i)), String.trim (String.sub f (i + 1) (String.length f - i - 1)))) (String.index_opt f '='))

(* a long or foreign one comes as name*=utf-8''…, or in pieces: name*0*=…, name*1=… *)
let parameter name l =
  match List.assoc_opt name l with
  | Some v -> Some (words v)
  | None ->
    let piece k v =
      let v = if String.ends_with ~suffix:"*" k then percent v else v in
      match String.split_on_char '\'' v with [ charset; _; v ] when String.ends_with ~suffix:"*" k -> utf8 charset v | _ -> v
    in
    let pieces = List.filter (fun (k, _) -> String.starts_with ~prefix:(name ^ "*") k) l in
    let number (k, _) = match String.split_on_char '*' k with _ :: n :: _ -> Option.value (int_of_string_opt n) ~default:0 | _ -> 0 in
    if pieces = [] then None else Some (String.concat "" (List.map (fun (k, v) -> piece k v) (List.sort (fun a b -> compare (number a) (number b)) pieces)))

(* ── the parts ── *)

let rec unfold = function
  | a :: b :: rest when b <> "" && (b.[0] = ' ' || b.[0] = '\t') -> unfold ((a ^ " " ^ String.trim b) :: rest)
  | l :: rest -> l :: unfold rest
  | [] -> []

let header l = Option.map (fun i -> (String.trim (String.sub l 0 i), String.trim (String.sub l (i + 1) (String.length l - i - 1)))) (String.index_opt l ':')

let rec split_at p before = function [] -> (List.rev before, []) | l :: rest when p l -> (List.rev before, rest) | l :: rest -> split_at p (l :: before) rest

(* what stands between the lines --boundary, up to --boundary-- *)
let rec between boundary lines =
  let is_end l = String.trim l = "--" ^ boundary ^ "--" and is_mark l = String.trim l = "--" ^ boundary in
  let own, rest = split_at (fun l -> is_mark l || is_end l) [] lines in
  own :: (match rest with [] -> [] | _ when List.length own < List.length lines && is_end (List.nth lines (List.length own)) -> [] | _ -> between boundary rest)

let none = { text = ""; html = ""; attachments = [] }

let rec read ~headers body =
  let field name = Option.value (Http_client.find name headers) ~default:"" in
  let kind, given = match fields (field "content-type") with t :: l when t <> "" -> (small t, parameters l) | _ -> ("text/plain", []) in
  let place, more = match fields (field "content-disposition") with t :: l -> (small t, parameters l) | [] -> ("", []) in
  match parameter "boundary" given with
  | Some boundary when String.starts_with ~prefix:"multipart/" kind ->
    let part lines =
      let head, body = split_at (( = ) "") [] lines in
      read ~headers:(List.filter_map header (unfold head)) (String.concat "\n" body)
    in
    let either a b = if a = "" then b else a in
    List.fold_left
      (fun all p -> { text = either all.text p.text; html = either all.html p.html; attachments = all.attachments @ p.attachments })
      none
      (List.map part (match between boundary (String.split_on_char '\n' body) with _preamble :: parts -> parts | [] -> []))
  | _ -> (
    let data = match small (String.trim (field "content-transfer-encoding")) with "base64" -> base64 body | "quoted-printable" -> quoted body | _ -> body in
    let text () = utf8 (Option.value (parameter "charset" given) ~default:"") data in
    let filename = match parameter "filename" more with None -> parameter "name" given | f -> f in
    match kind with
    | "text/plain" when place <> "attachment" && filename = None -> { none with text = text () }
    | "text/html" when place <> "attachment" && filename = None -> { none with html = text () }
    | _ -> { none with attachments = [ { filename = Option.value filename ~default:""; content_type = kind; data } ] })

let%test "encoded words" =
  List.for_all (fun (s, is) -> words s = is)
    [ ("Receipt", "Receipt"); ("=?utf-8?B?R3LDvMOfZQ==?= an =?ISO-8859-1?Q?J=FCrgen_K.?=", "Grüße an Jürgen K."); ("=?utf-8?Q?a?= =?utf-8?Q?b?=", "ab"); ("1 =? 2", "1 =? 2") ]

let%fixture letter =
  {|Preamble
--outer
Content-Type: multipart/alternative;
 boundary=inner

--inner
Content-Type: text/plain; charset=utf-8
Content-Transfer-Encoding: quoted-printable

Your code is 42, J=C3=BCrgen, and this line is long enough to be bro=
ken

--inner
Content-Type: text/html; charset=utf-8
Content-Transfer-Encoding: base64

PGEgaHJlZj0iaHR0cHM6
Ly9zaG9wLnRlc3QvdiI+
R288L2E+

--inner--

--outer
Content-Type: application/pdf; name=bill.pdf
Content-Disposition: attachment; filename*0*=utf-8''R%C3%BCck;
 filename*1="schein; 1.pdf"
Content-Transfer-Encoding: base64

JVBERg==
--outer--
Epilogue|}

let%test_unit "a letter" =
  let is what = Hunt_unit.check_eq what in
  let m = read ~headers:[ ("Content-Type", {|multipart/mixed; boundary="outer"|}) ] letter in
  is "text" ~expected:"Your code is 42, Jürgen, and this line is long enough to be broken\n" ~got:m.text;
  is "html" ~expected:{|<a href="https://shop.test/v">Go</a>|} ~got:m.html;
  is "attachments" ~expected:[ ("Rückschein; 1.pdf", "application/pdf", "%PDF") ] ~got:(List.map (fun a -> (a.filename, a.content_type, a.data)) m.attachments);
  is "a plain one" ~expected:"Hello" ~got:(read ~headers:[] "Hello").text
