(* OCaml keeps no types at run time, so a value is shown by its shape in memory: exact for strings,
   floats, ints and int64s, lists and arrays by structure; a constant constructor reads as its number. *)

let max_nodes = 400
let max_depth = 12

let is_list v =
  (* a chain of two-field tag-0 blocks that ends in [] *)
  let rec go v n =
    if Obj.is_int v then n > 0 && (Obj.obj v : int) = 0
    else n < 100_000 && Obj.tag v = 0 && Obj.size v = 2 && go (Obj.field v 1) (n + 1)
  in
  (not (Obj.is_int v)) && go v 0

let float f =
  if Float.is_integer f && Float.abs f < 1e15 then Printf.sprintf "%.1f" f
  else
    let s = Printf.sprintf "%.12g" f in
    if float_of_string s = f then s else Printf.sprintf "%.17g" f

(* an OCaml literal that leaves readable text readable: only bytes that are not text are escaped *)
let string s =
  let b = Buffer.create (String.length s + 2) and n = String.length s in
  let rec go i =
    if i < n then
      match s.[i] with
      | '"' -> Buffer.add_string b "\\\""; go (i + 1)
      | '\'' -> Buffer.add_char b '\''; go (i + 1)
      | '\x00' .. '\x7f' as c -> Buffer.add_string b (Char.escaped c); go (i + 1)
      | _ ->
        let d = String.get_utf_8_uchar s i in
        let len = if Uchar.utf_decode_is_valid d then Uchar.utf_decode_length d else 1 in
        if Uchar.utf_decode_is_valid d then Buffer.add_substring b s i len else Buffer.add_string b (Char.escaped s.[i]);
        go (i + len)
  in
  Buffer.add_char b '"';
  go 0;
  Buffer.add_char b '"';
  Buffer.contents b

(* ── what the source says about a value ── *)

type shape =
  | Any
  | Bool
  | Char
  | Unit
  | Option of shape
  | Result of shape * shape
  | List of shape
  | Tuple of shape list
  | Constructor of string * shape list
  | Variants of (string * shape option) list
  | Sum of (string * shape list) list
  | Record of (string * shape) list
  | Same of shape ref

(* an exception, or any other constructor of an extensible type: a block that names itself *)
let extension_name v =
  if Obj.is_int v || Obj.tag v <> Obj.object_tag || Obj.size v <> 2 then None
  else
    let name = Obj.field v 0 in
    if Obj.is_block name && Obj.tag name = Obj.string_tag then Some (Obj.obj name : string) else None

let plain_block v = Obj.is_block v && Obj.tag v < Obj.no_scan_tag && Obj.tag v <> Obj.object_tag && Obj.tag v <> Obj.closure_tag && Obj.tag v <> Obj.lazy_tag

(* as the compiler numbers `Name *)
let variant_name v l =
  let hash name =
    let h = String.fold_left (fun h c -> ((223 * h) + Char.code c) land 0x7FFFFFFF) 0 name in
    (* less 2^31, in two steps: JavaScript has no such number *)
    if h > 0x3FFFFFFF then h - 0x7FFFFFFF - 1 else h
  in
  if Obj.is_int v then List.find_opt (fun (name, _) -> hash name = Obj.obj v) l else None

let shaped shape v =
  let b = Buffer.create 64 and nodes = ref 0 in
  let add = Buffer.add_string b in
  (* [part]: an argument, which wants parentheses if it has an argument itself *)
  let rec go ?(part = false) depth shape v =
    incr nodes;
    if !nodes > max_nodes || depth > max_depth then add "..."
    else
      match shape with
      | Bool when Obj.is_int v -> add (if Obj.obj v then "true" else "false")
      | Char when Obj.is_int v -> add (Printf.sprintf "%C" (Obj.obj v : char))
      | Unit when Obj.is_int v -> add "()"
      | Option _ when Obj.is_int v -> add "None"
      | Option s when plain_block v && Obj.size v = 1 -> applied ~part depth "Some" [ s ] v
      | Result (ok, error) when plain_block v && Obj.size v = 1 -> if Obj.tag v = 0 then applied ~part depth "Ok" [ ok ] v else applied ~part depth "Error" [ error ] v
      | List s when Obj.is_int v || is_list v -> sequence depth "[" "]" (elements v []) (fun _ -> s)
      | Tuple shapes when plain_block v && Obj.size v = List.length shapes -> tuple depth shapes v
      | Constructor (name, []) when Obj.is_int v -> add name
      | Constructor (name, (_ :: _ as args)) when plain_block v && extension_name (Obj.field v 0) = None ->
        if Obj.size v = List.length args then applied ~part depth name args v
        else if Obj.size v = 1 then applied ~part depth name [ Tuple args ] v
        else applied ~part depth name (List.init (Obj.size v) (fun _ -> Any)) v
      | Variants l when Obj.is_int v && variant_name v l <> None -> add ("`" ^ fst (Option.get (variant_name v l)))
      | Variants l when plain_block v && Obj.tag v = 0 && Obj.size v = 2 && variant_name (Obj.field v 0) l <> None ->
        let name, s = Option.get (variant_name (Obj.field v 0) l) in
        application ~part ("`" ^ name) (fun () -> go ~part:true (depth + 1) (Option.value s ~default:Any) (Obj.field v 1))
      | Same s -> decr nodes; go ~part depth !s v
      | Record fields when Obj.is_block v && Obj.size v = List.length fields && (plain_block v || Obj.tag v = Obj.double_array_tag) -> record depth fields v
      | Sum l -> (
        let of_kind constant = List.filter (fun (_, args) -> (args = []) = constant) l in
        match if Obj.is_int v && Obj.obj v >= 0 then List.nth_opt (of_kind true) (Obj.obj v) else if plain_block v then List.nth_opt (of_kind false) (Obj.tag v) else None with
        | Some (name, []) -> add name
        | Some (name, [ Record fields ]) when Obj.size v = List.length fields ->
          application ~part name (fun () -> record depth fields v)
        | Some (name, args) when Obj.size v = List.length args -> applied ~part depth name args v
        | _ -> any ~part depth v)
      | _ -> any ~part depth v
  and any ~part depth v =
    if Obj.is_int v then add (string_of_int (Obj.obj v))
    else
      let tag = Obj.tag v in
      if tag = Obj.string_tag then add (string (Obj.obj v))
      else if tag = Obj.double_tag then add (float (Obj.obj v))
      else if tag = Obj.double_array_tag then
        sequence depth "[|" "|]" (List.map Obj.repr (Array.to_list (Obj.obj v : float array))) (fun _ -> Any)
      else if tag = Obj.custom_tag then custom v
      else if tag = Obj.forward_tag then go depth Any (Obj.field v 0)
      else if tag = Obj.lazy_tag then add "<lazy>"
      else if tag = Obj.closure_tag || tag = Obj.infix_tag then add "<fun>"
      else if tag = Obj.object_tag then add (Option.value (extension_name v) ~default:"<object>")
      else if tag >= Obj.no_scan_tag then add "<abstract>"
      else if is_list v then sequence depth "[" "]" (elements v []) (fun _ -> Any)
      else
        match if tag = 0 && Obj.size v > 1 then extension_name (Obj.field v 0) else None with
        | Some name ->
          application ~part name (fun () ->
              if Obj.size v = 2 then go ~part:true (depth + 1) Any (Obj.field v 1)
              else sequence ~sep:", " depth "(" ")" (List.init (Obj.size v - 1) (fun i -> Obj.field v (i + 1))) (fun _ -> Any))
        | None ->
          if tag > 0 then add (Printf.sprintf "#%d" tag);
          sequence ~sep:", " depth "(" ")" (fields v) (fun _ -> Any)
  and record depth fields v =
    let field i = if Obj.tag v = Obj.double_array_tag then Obj.repr (Obj.double_field v i) else Obj.field v i in
    add "{ ";
    List.iteri (fun i (name, s) -> if i > 0 then add "; "; add name; add " = "; go (depth + 1) s (field i)) fields;
    add " }"
  and fields v = List.init (Obj.size v) (Obj.field v)
  and tuple depth shapes v = sequence ~sep:", " depth "(" ")" (fields v) (List.nth shapes)
  and application ~part name argument = if part then add "("; add name; add " "; argument (); if part then add ")"
  and applied ~part depth name shapes v =
    application ~part name (fun () -> match shapes with [ s ] -> go ~part:true (depth + 1) s (Obj.field v 0) | _ -> tuple depth shapes v)
  and elements v acc = if Obj.is_int v then List.rev acc else elements (Obj.field v 1) (Obj.field v 0 :: acc)
  and sequence ?(sep = "; ") depth opening closing items shape =
    add opening;
    let rec each i = function
      | [] -> ()
      | _ when !nodes > max_nodes -> add (if i = 0 then "..." else sep ^ "...")
      | x :: rest ->
        if i > 0 then add sep;
        go (depth + 1) (shape i) x;
        each (i + 1) rest
    in
    each 0 items;
    add closing
  and custom v =
    match Sys_stubs.custom_id v with
    | "_j" -> add (Int64.to_string (Obj.obj v) ^ "L")
    | "_i" -> add (Int32.to_string (Obj.obj v) ^ "l")
    | "_n" -> add (Nativeint.to_string (Obj.obj v) ^ "n")
    | _ -> add "<custom>"
  in
  go 0 shape (Obj.repr v);
  Buffer.contents b
let%test_unit "a variant by its name, also one whose number is below zero" =
  let state = (Variants [ ("Paid", None); ("Shipped", None); ("Lost", Some Bool) ]) in
  let shown expected v = Hunt_unit.check_eq "variant" ~expected ~got:(shaped state v) in
  shown "`Paid" `Paid;
  shown "`Shipped" `Shipped;
  shown "`Lost true" (`Lost true)

let value v = shaped Any v
let%fixture shown what expected v = Hunt_unit.check_eq what ~expected ~got:(value v)
let%test_unit "values by their shape" =
  let open struct type person = { name : string; age : int } [@@warning "-unused-field"] end in
  shown "int" "42" 42;
  shown "string" {|"a\nb"|} "a\nb";
  shown "text stays text" {|"café ☕ it's \"ok\" \255"|} "café ☕ it's \"ok\" \255";
  shown "float" "1.5" 1.5;
  shown "list" "[1; 2; 3]" [ 1; 2; 3 ];
  shown "strings" {|["a"; "b"]|} [ "a"; "b" ];
  shown "pair" {|("a", 1)|} ("a", 1);
  shown "record" {|("ada", 36)|} { name = "ada"; age = 36 };
  shown "int64" "7L" 7L
let%test "a value that contains itself ends" =
  let rec ring = 1 :: 2 :: ring in
  String.length (value ring) < 5000
let%test "functions and big trees are survivable" =
  let open struct type tree = Leaf | Node of tree * int * tree end in
  let rec grow n = if n = 0 then Leaf else Node (grow (n - 1), n, grow (n - 1)) in
  value (fun x -> x + 1) <> "" && String.length (value (grow 12)) < 5000

let is_function v =
  let v = Obj.repr v in
  Obj.is_block v && (Obj.tag v = Obj.closure_tag || Obj.tag v = Obj.infix_tag)

let is_string v =
  let v = Obj.repr v in
  (not (Obj.is_int v)) && Obj.tag v = Obj.string_tag
