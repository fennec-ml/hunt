open Hunt_unit
open Hunt_unit.Html

let%test_unit "the forms of a page" =
  let page =
    {|<p>a < b</p><!-- <form action="/no"> --><script>"<form action='/no'>"</script>
      <form action="/search"><input name=q></form>
      <FORM method=post action="/items?a=1&amp;b=2">
        <input type="hidden" name="_token" value="a&quot;b&#39;c"><input value='7' name='rev' type='hidden' />
        <textarea name="note"></textarea><select name=kind></select><button>Go</button>
      </FORM>|}
  in
  check_eq "forms" ~got:(forms page)
    ~expected:
      [ { action = Some "/search"; meth = "GET"; fields = [ "q" ]; hidden = [] };
        { action = Some "/items?a=1&b=2"; meth = "POST"; fields = [ "_token"; "rev"; "note"; "kind" ];
          hidden = [ ("_token", "a\"b'c"); ("rev", "7") ] } ];
  check_eq "hidden" ~expected:[ ("_token", "a\"b'c"); ("rev", "7") ] ~got:(hidden page)

let%test "unescape leaves what is no entity" = unescape "a & b &nope; &#65;&#x42; &#; &" = "a & b &nope; AB &#; &"
let%prop "scanning is total" = fun (s : string) -> ignore (forms ("<" ^ s)); true
