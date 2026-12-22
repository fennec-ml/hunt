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
