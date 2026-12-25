type 'a edit = Keep of 'a | Drop of 'a | Add of 'a

(* Longest common subsequence over what is left between the common head and tail. Quadratic, so bounded:
   past [limit] cells the middle is shown as all dropped, then all added. *)
let limit = 4_000_000

let middle a b =
  let n = Array.length a and m = Array.length b in
  if n = 0 || m = 0 || n * m > limit then
    List.map (fun x -> Drop x) (Array.to_list a) @ List.map (fun x -> Add x) (Array.to_list b)
  else begin
    let t = Array.make_matrix (n + 1) (m + 1) 0 in
    for i = n - 1 downto 0 do
      for j = m - 1 downto 0 do
        t.(i).(j) <- (if String.equal a.(i) b.(j) then t.(i + 1).(j + 1) + 1 else max t.(i + 1).(j) t.(i).(j + 1))
      done
    done;
    let rec walk i j acc =
      if i = n && j = m then List.rev acc
      else if i < n && j < m && String.equal a.(i) b.(j) then walk (i + 1) (j + 1) (Keep a.(i) :: acc)
      else if j = m || (i < n && t.(i + 1).(j) >= t.(i).(j + 1)) then walk (i + 1) j (Drop a.(i) :: acc)
      else walk i (j + 1) (Add b.(j) :: acc)
    in
    walk 0 0 []
  end

let lines a b =
  let a = Array.of_list a and b = Array.of_list b in
  let n = Array.length a and m = Array.length b in
  let head = ref 0 in
  while !head < min n m && String.equal a.(!head) b.(!head) do incr head done;
  let tail = ref 0 in
  while !tail < min n m - !head && String.equal a.(n - 1 - !tail) b.(m - 1 - !tail) do incr tail done;
  let keep from len = List.init len (fun i -> Keep a.(from + i)) in
  keep 0 !head
  @ middle (Array.sub a !head (n - !head - !tail)) (Array.sub b !head (m - !head - !tail))
  @ keep (n - !tail) !tail
let%fixture apply edits = List.filter_map (function Keep l | Add l -> Some l | Drop _ -> None) edits
let%fixture undo edits = List.filter_map (function Keep l | Drop l -> Some l | Add _ -> None) edits
let%prop "the edits lead from one to the other" = fun (a : int list) (b : int list) ->
  let small l = List.filteri (fun i _ -> i < 60) l |> List.map (fun n -> string_of_int (abs n mod 4)) in
  let a = small a and b = small b in
  let edits = lines a b in
  apply edits = b && undo edits = a

(* unchanged lines more than [context] away from a change become one "…" line *)
let render ?(context = 3) ~expected ~got () =
  let edits = Array.of_list (lines (String.split_on_char '\n' expected) (String.split_on_char '\n' got)) in
  let n = Array.length edits in
  let near = Array.make n false in
  Array.iteri
    (fun i e ->
      match e with
      | Keep _ -> ()
      | Drop _ | Add _ -> for j = max 0 (i - context) to min (n - 1) (i + context) do near.(j) <- true done)
    edits;
  let b = Buffer.create 256 in
  let line style s = Buffer.add_string b (Term.paint style s); Buffer.add_char b '\n' in
  Array.iteri
    (fun i e ->
      match e with
      | Drop l -> line Term.Red ("- " ^ l)
      | Add l -> line Term.Green ("+ " ^ l)
      | Keep l when near.(i) -> line Term.Dim ("  " ^ l)
      | Keep _ -> if i = 0 || near.(i - 1) then line Term.Dim "  ...")
    edits;
  Buffer.contents b

(* a single line: both values, and a mark under the first character that differs *)
let one_line expected got =
  let n = min (String.length expected) (String.length got) in
  let rec first i = if i < n && expected.[i] = got.[i] then first (i + 1) else i in
  let at = first 0 in
  Printf.sprintf "expected: %S\ngot:      %S%s" expected got
    (if at = 0 || at > 100 then "" else "\n" ^ String.make (11 + String.length (String.escaped (String.sub expected 0 at))) ' ' ^ "^")

let strings ~expected ~got =
  if String.contains expected '\n' || String.contains got '\n' then
    let body = render ~expected ~got () in
    "- expected\n+ got\n" ^ String.sub body 0 (String.length body - 1)
  else one_line expected got
let%golden "a changed line in its surroundings" =
  let text k = String.concat "\n" (List.init 12 (fun i -> if i = 6 then k else Printf.sprintf "line %d" i)) in
  strings ~expected:(text "old") ~got:(text "new")
  [@@is {|
    - expected
    + got
      ...
      line 3
      line 4
      line 5
    - old
    + new
      line 7
      line 8
      line 9
      ...
    |}]
let%golden "one line: a mark where they part" = strings ~expected:"Product #8 left" ~got:"Product #7 left"
  [@@is {|
    expected: "Product #8 left"
    got:      "Product #7 left"
                        ^
    |}]
let%golden "a trailing space can be seen" = strings ~expected:"total: 5" ~got:"total: 5 "
  [@@is {|
    expected: "total: 5"
    got:      "total: 5 "
                       ^
    |}]
