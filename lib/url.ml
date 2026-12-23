type t = { scheme : string; host : string; port : int; path : string }

let parse raw =
  let scheme, rest =
    match Hunt_unit.Text.index_of raw "://" with
    | Some i -> (String.lowercase_ascii (String.sub raw 0 i), String.sub raw (i + 3) (String.length raw - i - 3))
    | None -> ("http", raw)
  in
  let cut = String.fold_left (fun (i, at) c -> (i + 1, if at < 0 && (c = '/' || c = '?' || c = '#') then i else at)) (0, -1) rest |> snd in
  let authority, path = if cut < 0 then (rest, "") else (String.sub rest 0 cut, String.sub rest cut (String.length rest - cut)) in
  let default = if scheme = "https" || scheme = "wss" then 443 else 80 in
  let named h = if h = "" then "localhost" else h in
  let n = String.length authority in
  let host, port =
    match String.rindex_opt authority ']', String.rindex_opt authority ':' with
    | Some b, Some c when c < b -> (authority, default) (* [::1] *)
    | _, Some c -> (named (String.sub authority 0 c), Option.value (int_of_string_opt (String.sub authority (c + 1) (n - c - 1))) ~default)
    | _, None -> (named authority, default)
  in
  let host = if String.length host > 2 && host.[0] = '[' then String.sub host 1 (String.length host - 2) else host in
  { scheme; host; port; path }

let origin u =
  Printf.sprintf "%s://%s:%d" u.scheme (if String.contains u.host ':' then "[" ^ u.host ^ "]" else u.host) u.port

let tls u = u.scheme = "https" || u.scheme = "wss"

let is_here host =
  List.mem host [ "localhost"; "127.0.0.1"; "::1"; "0.0.0.0" ] || List.exists (fun suffix -> String.ends_with ~suffix host) [ ".localhost"; ".test" ]

let local ?(https = false) port = Printf.sprintf "http%s://localhost:%d" (if https then "s" else "") port

let%test "this machine" = List.for_all is_here [ "localhost"; "admin.localhost"; "shop.test"; "::1" ] && not (List.exists is_here [ "example.com"; "localhost.example.com" ])
let%test "whole" = parse "http://localhost:4000/api/x" = { scheme = "http"; host = "localhost"; port = 4000; path = "/api/x" }
let%test "no scheme" = parse "example.com:8080" = { scheme = "http"; host = "example.com"; port = 8080; path = "" }
let%test "https has its own port" = parse "https://acme.com" = { scheme = "https"; host = "acme.com"; port = 443; path = "" }
let%test "a query without a path" = (parse "http://h?a=1:2").path = "?a=1:2" && (parse "http://h?a=1:2").host = "h"
let%test "ipv6" = parse "http://[::1]:80/x" = { scheme = "http"; host = "::1"; port = 80; path = "/x" } && (parse "http://[::1]").host = "::1"
let%test "origin keeps ipv6 brackets" = origin (parse "http://[::1]:81/x") = "http://[::1]:81"
let%prop "total" = fun (s : string) -> ignore (parse s); true
