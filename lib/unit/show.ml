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

let value v =
  let b = Buffer.create 64 and nodes = ref 0 in
  let add = Buffer.add_string b in
  let rec go depth v =
    incr nodes;
    if !nodes > max_nodes || depth > max_depth then add "..."
    else if Obj.is_int v then add (string_of_int (Obj.obj v))
    else
      let tag = Obj.tag v in
      if tag = Obj.string_tag then add (string (Obj.obj v))
      else if tag = Obj.double_tag then add (float (Obj.obj v))
      else if tag = Obj.double_array_tag then
        sequence depth "[|" "|]" (List.map Obj.repr (Array.to_list (Obj.obj v : float array)))
      else if tag = Obj.custom_tag then custom v
      else if tag = Obj.forward_tag then go depth (Obj.field v 0)
      else if tag = Obj.lazy_tag then add "<lazy>"
      else if tag = Obj.closure_tag || tag = Obj.infix_tag then add "<fun>"
      else if tag = Obj.object_tag then add "<object>"
      else if tag >= Obj.no_scan_tag then add "<abstract>"
      else if is_list v then sequence depth "[" "]" (elements v [])
      else begin
        if tag > 0 then add (Printf.sprintf "#%d" tag);
        sequence ~sep:", " depth "(" ")" (List.init (Obj.size v) (Obj.field v))
      end
  and elements v acc = if Obj.is_int v then List.rev acc else elements (Obj.field v 1) (Obj.field v 0 :: acc)
  and sequence ?(sep = "; ") depth opening closing items =
    add opening;
    let rec each first = function
      | [] -> ()
      | _ when !nodes > max_nodes -> add (if first then "..." else sep ^ "...")
      | x :: rest ->
        if not first then add sep;
        go (depth + 1) x;
        each false rest
    in
    each true items;
    add closing
  and custom v =
    match Sys_stubs.custom_id v with
    | "_j" -> add (Int64.to_string (Obj.obj v) ^ "L")
    | "_i" -> add (Int32.to_string (Obj.obj v) ^ "l")
    | "_n" -> add (Nativeint.to_string (Obj.obj v) ^ "n")
    | _ -> add "<custom>"
  in
  go 0 (Obj.repr v);
  Buffer.contents b

let is_string v =
  let v = Obj.repr v in
  (not (Obj.is_int v)) && Obj.tag v = Obj.string_tag
