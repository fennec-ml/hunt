open Hunt_unit

let%fixture list = {|<h2 class=a>Fruit</h2><ul><li><a href="/pears">Pears</a><li><a href="/plums">Plums</a></ul>|}

let%test "what a rendered part says" =
  Page.text "h2" list = "Fruit" && Page.texts "li" list = [ "Pears"; "Plums" ] && Page.attr "link=Plums" "href" list = Some "/plums"
  && Page.attrs "a" "href" list = [ "/pears"; "/plums" ] && Page.count "li" list = 2 && Page.has "heading=Fruit" list && not (Page.has "button" list)

let%test "what is not there" =
  raised (fun () -> Page.text "link=Figs" list) = Some (Check_failed "nothing matches \"link=Figs\"\neach link there is: \"Pears\", \"Plums\"")
