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

(* what the author wrote at [span]; read only when a test failed *)
let text ~file span =
  match Build.find_source file with
  | None -> None
  | Some path -> (
    match Build.read path with
    | exception Sys_error _ -> None
    | all ->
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
