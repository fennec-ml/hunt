(* a span is written "line:col-line:col": one constant in the test's code, read only on a failure *)
type span = string
type place = { line : int; col : int; end_line : int; end_col : int }

let place span = Scanf.sscanf span "%d:%d-%d:%d" (fun line col end_line end_col -> { line; col; end_line; end_col })
let line span = (place span).line

(* the byte offset of a line and column in a text *)
let offset text line col =
  let rec go n from = if n <= 1 then Some from else match String.index_from_opt text from '\n' with Some i -> go (n - 1) (i + 1) | None -> None in
  match go line 0 with Some o when o + col <= String.length text -> Some (o + col) | _ -> None

let bounds text span =
  let s = place span in
  match offset text s.line s.col, offset text s.end_line s.end_col with
  | Some a, Some b when a <= b -> Some (a, b)
  | _ -> None

let one_line s =
  String.map (function '\n' | '\t' | '\r' -> ' ' | c -> c) s |> String.split_on_char ' ' |> List.filter (( <> ) "") |> String.concat " "

(* The copy that dune's [copy_files#] makes begins with [# 1 "the/source.ml"], a line that the source has not. *)
let without_directive copy =
  if String.starts_with ~prefix:"# 1 \"" copy then
    match String.index_opt copy '\n' with
    | Some i -> (String.sub copy 0 (i + 1), String.sub copy (i + 1) (String.length copy - i - 1))
    | None -> ("", copy)
  else ("", copy)
let%test "a copy is the source without its first line" =
  without_directive "# 1 \"a.ml\"\nlet x = 1\n" = ("# 1 \"a.ml\"\n", "let x = 1\n") && without_directive "let x = 1\n" = ("", "let x = 1\n")

(* what the author wrote at [span]; read only when a test failed *)
let text ~file span =
  match Build.find_source file with
  | None -> None
  | Some path -> (
    match Build.read path with
    | exception Sys_error _ -> None
    | copy ->
      let _, all = without_directive copy in
      Option.map
        (fun (a, b) ->
          let s = one_line (String.sub all a (b - a)) in
          if String.length s > 160 then String.sub s 0 157 ^ "..." else s)
        (bounds all span))

let replace all edits =
  (* last first, so earlier offsets stay true *)
  List.filter_map (fun (span, by) -> Option.map (fun (a, b) -> (a, b, by)) (bounds all span)) edits
  |> List.sort (fun (a, _, _) (b, _, _) -> compare b a)
  |> List.fold_left (fun s (a, b, by) -> String.sub s 0 a ^ by ^ String.sub s b (String.length s - b)) all
let%test "replacing several spans at once" =
  replace "one\ntwo\nthree\n" [ ("1:0-1:3", "1"); ("3:0-3:5", "3") ] = "1\ntwo\n3\n"
let%test "inserting at a point" = replace "let x = 1\n" [ ("1:9-1:9", " (* one *)") ] = "let x = 1 (* one *)\n"
