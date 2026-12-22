type spans = string
type shape = string

let any = ""
let shape s : Show.shape = if s = any then Any else Marshal.from_string s 0

type miss = { spans : spans; found : found }

and found =
  | False
  | Sides of shape * Obj.t * shape * Obj.t
  | Given of shape * Obj.t list
  | Row of shape * Obj.t

(* of the running test, the last first *)
let misses : miss list ref = ref []

let note spans found = misses := { spans; found } :: !misses

let leaf spans holds = if not holds then note spans False; holds

let compare_as left right spans op a b =
  let holds = op a b in
  if not holds then note spans (Sides (left, Obj.repr a, right, Obj.repr b));
  holds

let compare spans op a b = compare_as any any spans op a b

let called shape spans holds a = if not holds then note spans (Given (shape, [ Obj.repr a ])); holds
let called2 shape spans holds a b = if not holds then note spans (Given (shape, [ Obj.repr a; Obj.repr b ])); holds
let called3 shape spans holds a b c = if not holds then note spans (Given (shape, [ Obj.repr a; Obj.repr b; Obj.repr c ])); holds
let given shape spans f a = called shape spans (f a) a
let given2 shape spans f a b = called2 shape spans (f a b) a b
let given3 shape spans f a b c = called3 shape spans (f a b c) a b c

type mark = miss list

let mark () = !misses
let back m = misses := m; true

let row shape spans f x =
  let before = !misses in
  misses := [];
  let holds = f x in
  misses := if holds then before else !misses @ ({ spans; found = Row (shape, Obj.repr x) } :: before);
  holds

let print s v = Show.shaped (shape s) v

(* ── in words ── *)

let long = 400
let clip s = if String.length s <= long then s else String.sub s 0 long ^ "..."
let several_lines v = Show.is_string v && String.contains (Obj.obj v : string) '\n'

let explain ~file misses =
  let source span = match Source.text ~file span with Some s -> s | None -> Printf.sprintf "line %d" (Source.line span) in
  let is_false span = match source span with "false" -> "false" | s -> "false: " ^ s in
  let say { spans; found } ~last =
    let whole, parts = match String.split_on_char ' ' spans with s :: rest -> (s, rest) | [] -> (spans, []) in
    match found with
    | False -> [ is_false whole ]
    | Sides (_, a, _, b) when Show.is_string a && Show.is_string b && (several_lines a || several_lines b) ->
      [ source whole; "- left"; "+ right"; Diff.render ~expected:(Obj.obj a) ~got:(Obj.obj b) () ]
    | Sides (left, a, right, b) -> [ source whole; "left:  " ^ Show.shaped (shape left) a; "right: " ^ Show.shaped (shape right) b ]
    | Given (shapes, values) ->
      let shapes = match shape shapes with Tuple l -> l | _ -> List.map (fun _ -> Show.Any) values in
      (* a function shows nothing *)
      let one part (s, v) = if Show.is_function v then None else Some (Printf.sprintf "  %s = %s" (source part) (clip (Show.shaped s v))) in
      is_false whole :: List.filter_map Fun.id (List.map2 one parts (List.combine shapes values))
    | Row (element, x) -> (if last then [ is_false whole ] else []) @ [ Printf.sprintf "for %s" (clip (Show.shaped (shape element) x)) ]
  in
  let rec go = function
    | [] -> []
    | [ m ] -> say m ~last:true
    | m :: rest -> let said = say m ~last:false in said @ go rest
  in
  match go (List.rev misses) with [] -> "false" | lines -> String.concat "\n" lines

let judge ~file condition =
  misses := [];
  if condition () then Ok () else Error (explain ~file !misses)
