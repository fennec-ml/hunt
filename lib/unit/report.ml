type outcome = Passed | Failed of string | Skipped of string
type case = { tier : string; name : string; file : string; line : int; ms : float; outcome : outcome }
let%fixture three =
  [ { tier = "unit"; name = "a <b> & \"c\""; file = "src/a.ml"; line = 3; ms = 1.25; outcome = Passed };
    { tier = "http"; name = "login"; file = "test/login.ml"; line = 9; ms = 20.; outcome = Failed "status 500\nbody: <html>" };
    { tier = "http"; name = "wipe"; file = "test/login.ml"; line = 20; ms = 0.; outcome = Skipped "manual" } ]

let folder = lazy (Env.get "HUNT_REPORT")
let cases : case list ref = ref []
let add c = if Lazy.force folder <> None then cases := c :: !cases

let xml s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string b "&amp;" | '<' -> Buffer.add_string b "&lt;" | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '\n' | '\t' as c -> Buffer.add_char b c
      | c when Char.code c < 32 -> Buffer.add_char b '?'
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let first_line s = match String.index_opt s '\n' with Some i -> String.sub s 0 i | None -> s

let junit cases =
  let b = Buffer.create 1024 in
  let pr fmt = Printf.bprintf b fmt in
  let count f = List.length (List.filter f cases) in
  let total = List.fold_left (fun a c -> a +. c.ms) 0. cases in
  pr "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<testsuites tests=\"%d\" failures=\"%d\" time=\"%.3f\">\n" (List.length cases)
    (count (fun c -> match c.outcome with Failed _ -> true | _ -> false)) (total /. 1000.);
  let suite c = (c.tier, if c.file = "" then c.tier else c.file) in
  List.sort_uniq compare (List.map suite cases)
  |> List.iter (fun ((tier, name) as key) ->
         let own = List.filter (fun c -> suite c = key) cases in
         let failures = List.length (List.filter (fun c -> match c.outcome with Failed _ -> true | _ -> false) own) in
         let skipped = List.length (List.filter (fun c -> match c.outcome with Skipped _ -> true | _ -> false) own) in
         pr "  <testsuite name=\"%s\" package=\"%s\" tests=\"%d\" failures=\"%d\" skipped=\"%d\" time=\"%.3f\">\n" (xml name) tier
           (List.length own) failures skipped (List.fold_left (fun a c -> a +. c.ms) 0. own /. 1000.);
         List.iter
           (fun c ->
             pr "    <testcase name=\"%s\" classname=\"%s\" file=\"%s\" line=\"%d\" time=\"%.4f\"" (xml c.name) (xml name) (xml c.file) c.line (c.ms /. 1000.);
             match c.outcome with
             | Passed -> pr "/>\n"
             | Skipped why -> pr "><skipped message=\"%s\"/></testcase>\n" (xml why)
             | Failed detail -> pr "><failure message=\"%s\">%s</failure></testcase>\n" (xml (first_line detail)) (xml detail))
           own;
         pr "  </testsuite>\n");
  pr "</testsuites>\n";
  Buffer.contents b
let%golden "JUnit" = junit three
  [@@is {|
    <?xml version="1.0" encoding="UTF-8"?>
    <testsuites tests="3" failures="1" time="0.021">
      <testsuite name="test/login.ml" package="http" tests="2" failures="1" skipped="1" time="0.020">
        <testcase name="login" classname="test/login.ml" file="test/login.ml" line="9" time="0.0200"><failure message="status 500">status 500
    body: &lt;html&gt;</failure></testcase>
        <testcase name="wipe" classname="test/login.ml" file="test/login.ml" line="20" time="0.0000"><skipped message="manual"/></testcase>
      </testsuite>
      <testsuite name="src/a.ml" package="unit" tests="1" failures="0" skipped="0" time="0.001">
        <testcase name="a &lt;b&gt; &amp; &quot;c&quot;" classname="src/a.ml" file="src/a.ml" line="3" time="0.0013"/>
      </testsuite>
    </testsuites>
    |}]

let json_string s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\"" | '\\' -> Buffer.add_string b "\\\\" | '\n' -> Buffer.add_string b "\\n"
      | c when Char.code c < 32 -> Printf.bprintf b "\\u%04x" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let jsonl cases =
  String.concat ""
    (List.map
       (fun c ->
         let outcome, detail = match c.outcome with Passed -> ("passed", "") | Failed d -> ("failed", d) | Skipped d -> ("skipped", d) in
         Printf.sprintf "{\"tier\":%s,\"name\":%s,\"file\":%s,\"line\":%d,\"ms\":%.3f,\"outcome\":\"%s\"%s}\n" (json_string c.tier)
           (json_string c.name) (json_string c.file) c.line c.ms outcome
           (if detail = "" then "" else ",\"detail\":" ^ json_string detail))
       cases)
let%golden "JSON lines" = jsonl three
  [@@is {|
    {"tier":"unit","name":"a <b> & \"c\"","file":"src/a.ml","line":3,"ms":1.250,"outcome":"passed"}
    {"tier":"http","name":"login","file":"test/login.ml","line":9,"ms":20.000,"outcome":"failed","detail":"status 500\nbody: <html>"}
    {"tier":"http","name":"wipe","file":"test/login.ml","line":20,"ms":0.000,"outcome":"skipped","detail":"manual"}
    |}]

let skips reasons =
  let times why = match List.length (List.filter (String.equal why) reasons) with 1 -> why | n -> Printf.sprintf "%s (%d)" why n in
  Printf.sprintf "%d skipped: %s" (List.length reasons) (String.concat ", " (List.map times (List.sort_uniq compare reasons)))

let write ~runner =
  match Lazy.force folder, List.rev !cases with
  | None, _ | _, [] -> ()
  | Some dir, all -> (
    let dir = if String.starts_with ~prefix:"/" dir then dir else Option.value (Build.workspace ()) ~default:(Sys.getcwd ()) ^ "/" ^ dir in
    let safe = String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.') as c -> c | _ -> '_') runner in
    cases := [];
    try
      Build.write (dir ^ "/" ^ safe ^ ".xml") (junit all);
      Build.write (dir ^ "/" ^ safe ^ ".jsonl") (jsonl all)
    with Sys_error m -> prerr_endline ("hunt: no report written: " ^ m))
