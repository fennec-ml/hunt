exception Mismatch of { expected : string option; got : string; how : string }

let chomp s =
  let n = String.length s in
  let rec stop i = if i > 0 && s.[i - 1] = '\n' then stop (i - 1) else i in
  String.sub s 0 (stop n)

let blank l = String.for_all (fun c -> c = ' ') l
let leading l = let n = String.length l in let rec go i = if i < n && l.[i] = ' ' then go (i + 1) else i in go 0

(* A block starts and ends on its own line; its content is indented with the code around it. *)
let read s =
  match String.split_on_char '\n' s with
  | "" :: (_ :: _ as rest) when blank (List.nth rest (List.length rest - 1)) ->
    let lines = List.filteri (fun i _ -> i < List.length rest - 1) rest in
    let margin = List.fold_left (fun m l -> if blank l then m else min m (leading l)) max_int lines in
    let cut l = if String.length l >= margin then String.sub l margin (String.length l - margin) else if blank l then "" else l in
    String.concat "\n" (List.map cut lines)
  | _ -> s

let same ~expected ~got = String.equal expected got || String.equal (chomp (read expected)) (chomp got)

let quoted body =
  let rec id n =
    let d = if n = 0 then "" else String.make n 'g' in
    if Text.contains body ("|" ^ d ^ "}") then id (n + 1) else d
  in
  let d = id 0 in
  Printf.sprintf "{%s|%s|%s}" d body d

let literal ~indent got =
  let got = if String.contains (chomp got) '\n' then chomp got else got in
  let pad = String.make indent ' ' in
  let block =
    "\n" ^ String.concat "\n" (List.map (fun l -> if l = "" then "" else pad ^ l) (String.split_on_char '\n' got)) ^ "\n" ^ pad
  in
  if String.contains got '\n' && String.equal (chomp (read block)) got then quoted block else quoted got
let%prop "what is written is what is read" = fun (s : string) ->
  let literal = literal ~indent:4 s in
  let start = String.index literal '|' + 1 and stop = String.rindex literal '|' in
  String.contains s '\r' || same ~expected:(String.sub literal start (stop - start)) ~got:s

(* ── inline goldens: corrections gathered per source file, written once at the end ── *)

let corrections : (string, (Source.span * string) list) Hashtbl.t = Hashtbl.create 4

let accept = ref "dune promote"

let inline ~file ~at ~expected got =
  match expected with
  | Some e when same ~expected:e ~got -> ()
  | _ ->
    let indent = 4 in
    let text = literal ~indent got in
    let text = if expected = None then Printf.sprintf "\n  [@@is %s]" text else text in
    let known = Option.value (Hashtbl.find_opt corrections file) ~default:[] in
    Hashtbl.replace corrections file ((at, text) :: List.remove_assoc at known);
    raise (Mismatch { expected = Option.map read expected; got = chomp got; how = !accept })
let%golden "one line" = "plain" [@@is {|plain|}]
let%golden "several lines, indented with the code" = "<ul>\n  <li>one</li>\n</ul>" [@@is {|
    <ul>
      <li>one</li>
    </ul>
    |}]

let corrected () = List.of_seq (Hashtbl.to_seq corrections)
let correct (file, edits) = Hashtbl.replace corrections file (edits @ Option.value (Hashtbl.find_opt corrections file) ~default:[])

let updating () = Env.on "HUNT_UPDATE"

(* dune compares <file>.corrected with <file> after an inline runner and offers the difference to
   [dune promote]; HUNT_UPDATE writes the source file itself. True when every correction landed. *)
let write_corrections () =
  let ok =
    Hashtbl.fold
      (fun file edits ok ->
        match Build.find_source file with
        | None -> false
        | Some path -> (
          let directive, source = Source.without_directive (Build.read path) in
          let fixed = Source.replace source edits in
          let target, text =
            match Build.workspace () with
            | Some w when updating () -> (w ^ "/" ^ file, fixed)
            | _ -> (path ^ ".corrected", directive ^ fixed)
          in
          match Build.write target text with () -> ok | exception Sys_error _ -> false))
      corrections true
  in
  Hashtbl.reset corrections;
  ok

(* ── golden files ── *)

let file path got =
  let expected = match Build.read path with s -> Some s | exception Sys_error _ -> None in
  match expected with
  | Some e when String.equal e got -> ()
  | _ when updating () -> Build.write (Build.in_source_dir path) got
  | expected ->
    let how =
      "HUNT_UPDATE=1 dune test" ^ if expected = None then Printf.sprintf ", with %s in the stanza's (deps)" path else ""
    in
    raise (Mismatch { expected; got; how })

let explain ~expected ~got ~how =
  match expected with
  | None -> Printf.sprintf "no golden yet. It would be:\n%s\naccept: %s" got how
  | Some e -> Printf.sprintf "%s\naccept: %s" (Diff.strings ~expected:e ~got) how
let%test_unit "a file beside the test" = file "golden.txt" "kept in a file\n"
let%test "a changed answer says how to accept it" =
  match file "golden.txt" "something else\n" with
  | () -> false
  | exception e -> Hunt_unit.contains (Hunt_unit.describe e) "HUNT_UPDATE=1"
