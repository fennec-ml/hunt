let elements selector html = Selector.all (Html.parse html) selector

let element selector html =
  let page = Html.parse html in
  match Selector.all page selector with
  | e :: _ -> e
  | [] -> Check.fail (Printf.sprintf "nothing matches %S\n%s" selector (Selector.nearest page selector))

let text selector html = Html.text (element selector html)
let texts selector html = List.map Html.text (elements selector html)
let attr selector name html = List.assoc_opt name (element selector html).attrs
let attrs selector name html = List.filter_map (fun (e : Html.element) -> List.assoc_opt name e.attrs) (elements selector html)
let count selector html = List.length (elements selector html)
let has selector html = elements selector html <> []
