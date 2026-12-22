open Hunt_unit.Text

let%test "contains" = contains "hello" "ell" && contains "hello" "" && (not (contains "hell" "hello")) && not (contains "" "a")
let%test "count_of does not overlap" = count_of "aaaa" "aa" = 2 && count_of "abc" "" = 0
let%test "index_of" = index_of "abcabc" "c" = Some 2 && index_of ~from:3 "abcabc" "c" = Some 5 && index_of "abc" "x" = None
let%test "all_after" = all_after {|<a href="/x"><a href="/y">|} {|href="|} = [ "/x"; "/y" ]
let%test "url_encode" = url_encode "a b&c/é~" = "a%20b%26c%2F%C3%A9~"

let%prop "a part is found where it is" = fun (a : string) (b : string) (c : string) ->
  match index_of (a ^ b ^ c) b with Some i -> i <= String.length a | None -> false
