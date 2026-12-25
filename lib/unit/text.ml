(* Reading a response the way a test does — find a fragment, count it, pull the values after a marker.
   Allocation-free comparisons, so a multi-MB body or binary stays cheap. *)

let at hay i needle =
  let nl = String.length needle in
  let rec same j = j = nl || (hay.[i + j] = needle.[j] && same (j + 1)) in
  i + nl <= String.length hay && same 0

let index_of ?(from = 0) hay needle =
  let last = String.length hay - String.length needle in
  let rec go i = if i > last then None else if at hay i needle then Some i else go (i + 1) in
  go (max 0 from)
let%test "index_of" = index_of "abcabc" "c" = Some 2 && index_of ~from:3 "abcabc" "c" = Some 5 && index_of "abc" "x" = None
let%prop "a part is found where it is" = fun (a : string) (b : string) (c : string) ->
  match index_of (a ^ b ^ c) b with Some i -> i <= String.length a | None -> false

let contains hay needle = needle = "" || index_of hay needle <> None
let%test "contains" = contains "hello" "ell" && contains "hello" "" && (not (contains "hell" "hello")) && not (contains "" "a")

let count_of hay needle =
  let n = String.length needle in
  let rec go from acc = match index_of ~from hay needle with Some i -> go (i + n) (acc + 1) | None -> acc in
  if n = 0 then 0 else go 0 0
let%test "count_of does not overlap" = count_of "aaaa" "aa" = 2 && count_of "abc" "" = 0

let all_after hay prefix =
  let rec go from acc =
    match index_of ~from hay prefix with
    | None -> List.rev acc
    | Some i -> (
      let start = i + String.length prefix in
      match String.index_from_opt hay start '"' with
      | Some stop -> go stop (String.sub hay start (stop - start) :: acc)
      | None -> List.rev acc)
  in
  go 0 []
let%test "all_after" = all_after {|<a href="/x"><a href="/y">|} {|href="|} = [ "/x"; "/y" ]

let url_encode s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (function
      | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~') as c -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b
let%test "url_encode" = url_encode "a b&c/é~" = "a%20b%26c%2F%C3%A9~"
