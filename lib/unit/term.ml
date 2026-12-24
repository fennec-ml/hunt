type caps = { color : bool; unicode : bool; status : bool; width : int }

let detect () =
  let tty = Sys_stubs.isatty_stdout () in
  let term = Option.value ~default:"" (Env.get "TERM") in
  let dumb = term = "dumb" in
  let color =
    if Env.get "NO_COLOR" <> None then false
    else Env.on "FORCE_COLOR" || Env.on "CLICOLOR_FORCE" || (tty && (not dumb) && term <> "")
  in
  let locale = String.concat "" (List.filter_map Env.get [ "LC_ALL"; "LC_CTYPE"; "LANG" ]) in
  let unicode =
    (not dumb) && (not (Env.on "HUNT_ASCII")) && Text.contains (String.lowercase_ascii locale) "utf"
  in
  let width =
    match Option.bind (Env.get "COLUMNS") int_of_string_opt with
    | Some n when n >= 40 -> min n 200
    | _ -> 80
  in
  { color; unicode; status = tty && not dumb; width }

(* detected once, on first use; a command-line flag may override it *)
let current = ref None

let caps () =
  match !current with
  | Some c -> c
  | None ->
    let c = detect () in
    current := Some c;
    c

let set c = current := Some c

type style = Bold | Dim | Red | Green | Yellow | Bad

let sgr = function Bold -> "1" | Dim -> "2" | Red -> "31" | Green -> "32" | Yellow -> "33" | Bad -> "1;31"
let paint_if on style s = if on then "\027[" ^ sgr style ^ "m" ^ s ^ "\027[0m" else s
let paint style s = paint_if (caps ()).color style s
let glyph ~unicode ~ascii = if (caps ()).unicode then unicode else ascii

(* ── the lines every caliber prints ── *)

let millis ms = Printf.sprintf (if ms < 10. then "(%.1fms)" else "(%.0fms)") ms

(* one string, one write: lines from concurrent tests never interleave *)
let out s =
  print_string s;
  flush stdout

let mark ~ok = if ok then paint Green (glyph ~unicode:"✓" ~ascii:"ok") else paint Red (glyph ~unicode:"✗" ~ascii:"FAIL")

let verdict_line ~ok ?(at = "") name ms =
  Printf.sprintf "  %s  %s %s%s\n" (mark ~ok) name (paint Dim (millis ms)) (if at = "" then "" else " " ^ paint Dim ("(" ^ at ^ ")"))

let indent text = String.split_on_char '\n' text |> List.map (fun l -> if l = "" then "\n" else "     " ^ l ^ "\n") |> String.concat ""
