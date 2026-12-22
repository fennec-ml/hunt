type t = { key : string; code : string; number : int; text : string; modifiers : int; commands : string list }

let mac = lazy (Sys.file_exists "/System/Library")

let modifier = function
  | "Alt" -> Some 1
  | "Control" | "Ctrl" -> Some 2
  | "Meta" | "Command" | "Cmd" -> Some 4
  | "Shift" -> Some 8
  | "Mod" -> Some (if Lazy.force mac then 4 else 2)
  | _ -> None

let named =
  [ ("Enter", 13); ("Tab", 9); ("Escape", 27); ("Space", 32); ("Backspace", 8); ("Delete", 46); ("Insert", 45); ("ArrowUp", 38); ("ArrowDown", 40);
    ("ArrowLeft", 37); ("ArrowRight", 39); ("Home", 36); ("End", 35); ("PageUp", 33); ("PageDown", 34) ]
  @ List.init 12 (fun i -> (Printf.sprintf "F%d" (i + 1), 112 + i))

let one_character s = s <> "" && Uchar.utf_decode_length (String.get_utf_8_uchar s 0) = String.length s

(* key, code, number, text *)
let plain name =
  match name, List.assoc_opt name named with
  | " ", _ | "Space", _ -> (" ", "Space", 32, " ")
  | _, Some n -> (name, name, n, if name = "Enter" then "\r" else "")
  | _ when one_character name -> (
    match Char.uppercase_ascii name.[0] with
    | 'A' .. 'Z' as c -> (name, Printf.sprintf "Key%c" c, Char.code c, name)
    | '0' .. '9' as c -> (name, Printf.sprintf "Digit%c" c, Char.code c, name)
    | _ -> (name, "", 0, name))
  | _ -> failwith (Printf.sprintf "no key is called %S; there are characters, %s, and Shift+, Control+, Alt+, Meta+, Mod+ before one" name (String.concat ", " (List.map fst named)))

let parse name =
  (* a + at the end is the key itself *)
  let rec split held s =
    match String.index_from_opt s (min 1 (String.length s)) '+' with
    | Some i when i < String.length s - 1 -> (
      match modifier (String.sub s 0 i) with
      | Some bit -> split (held lor bit) (String.sub s (i + 1) (String.length s - i - 1))
      | None -> (held, s))
    | _ -> (held, s)
  in
  let modifiers, rest = split 0 name in
  let key, code, number, text = plain rest in
  let shifted = modifiers land 8 <> 0 and commanding = modifiers land 7 <> 0 in
  let upper s = if shifted && String.length s = 1 then String.uppercase_ascii s else s in
  let commands =
    if modifiers land 4 = 0 || not (Lazy.force mac) then []
    else match String.lowercase_ascii key, shifted with
      | "a", _ -> [ "selectAll" ] | "c", _ -> [ "copy" ] | "x", _ -> [ "cut" ] | "v", _ -> [ "paste" ] | "z", false -> [ "undo" ] | "z", true -> [ "redo" ] | _ -> []
  in
  { key = upper key; code; number; text = (if commanding then "" else upper text); modifiers; commands }

let%test "a letter" = let k = parse "a" in k.key = "a" && k.code = "KeyA" && k.text = "a" && k.modifiers = 0
let%test "held together" = let k = parse "Control+Shift+k" in k.key = "K" && k.text = "" && k.modifiers = 10
let%test "plus" = (parse "+").text = "+" && (parse "Shift++").text = "+"
let%test "beyond ASCII" = (parse "ü").text = "ü"
let%test "an unknown one" = match parse "Return" with _ -> false | exception Failure m -> Hunt_unit.contains m "Enter"
