type t = (string * (string * float)) list

let empty = []

(* name, value, attributes by name in small letters *)
let parse header =
  let pair s = match String.index_opt s '=' with
    | Some i -> Some (String.trim (String.sub s 0 i), String.trim (String.sub s (i + 1) (String.length s - i - 1)))
    | None -> None
  in
  match String.split_on_char ';' header with
  | first :: attributes ->
    Option.map (fun (name, value) -> (name, value, List.map (fun (k, v) -> (String.lowercase_ascii k, v)) (List.filter_map pair attributes))) (pair first)
  | [] -> None

let all headers = List.filter_map (fun (k, v) -> if String.lowercase_ascii k = "set-cookie" then parse v else None) headers
let set_by headers = List.map (fun (name, value, _) -> (name, value)) (all headers)
let months = [ "jan"; "feb"; "mar"; "apr"; "may"; "jun"; "jul"; "aug"; "sep"; "oct"; "nov"; "dec" ]

(* "Thu, 01 Jan 1970 00:00:00 GMT", with spaces or dashes *)
let date s =
  try
    Scanf.sscanf (String.map (function '-' -> ' ' | c -> c) s) "%_s@, %d %s %d %d:%d:%d" (fun d m y h mi s ->
        Option.map
          (fun month -> Hunt_unit.time (Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d" (if y < 100 then 2000 + y else y) (month + 1) d h mi s))
          (List.find_index (String.equal (String.lowercase_ascii m)) months))
  with Scanf.Scan_failure _ | Failure _ | End_of_file | Invalid_argument _ -> None

let ends ~now attributes =
  match Option.bind (List.assoc_opt "max-age" attributes) float_of_string_opt, Option.bind (List.assoc_opt "expires" attributes) date with
  | Some seconds, _ -> now +. seconds
  | None, Some t -> t
  | None, None -> infinity

let after ~now headers jar =
  List.fold_left
    (fun jar (name, value, attributes) ->
      let rest = List.remove_assoc name jar and until = ends ~now attributes in
      if until <= now then rest else (name, (value, until)) :: rest)
    jar (all headers)

let at ~now jar = List.filter_map (fun (name, (value, until)) -> if now < until then Some (name, value) else None) jar

let%fixture after_these l = after ~now:1000. (List.map (fun v -> ("Set-Cookie", v)) l) empty

let%test "a newer cookie replaces the old one" = at ~now:1000. (after_these [ "a=1"; "b=1; Path=/"; "a=2" ]) = [ ("a", "2"); ("b", "1") ]

let%test "cookies taken back" =
  at ~now:1000. (after_these [ "a=1"; "b=1"; "a=; Max-Age=0"; "b=; Path=/; Expires=Thu, 01 Jan 1970 00:00:00 GMT"; "c=1; expires=Fri, 01-Jan-2100 00:00:00 GMT"; "d=1; Expires=soon" ])
  = [ ("d", "1"); ("c", "1") ]

let%test "cookies that end" =
  let jar = after_these [ "a=1; Max-Age=60; Expires=Fri, 01 Jan 2100 00:00:00 GMT"; "b=1; Expires=Thu, 01 Jan 1970 00:20:00 GMT" ] in
  List.map (fun now -> List.length (at ~now jar)) [ 1059.; 1060.; 1200. ] = [ 2; 1; 0 ]
