module Report = Hunt_unit.Report

let%fixture cases =
  [ { Report.tier = "unit"; name = "a <b> & \"c\""; file = "src/a.ml"; line = 3; ms = 1.25; outcome = Passed };
    { Report.tier = "http"; name = "login"; file = "test/login.ml"; line = 9; ms = 20.; outcome = Failed "status 500\nbody: <html>" };
    { Report.tier = "http"; name = "wipe"; file = "test/login.ml"; line = 20; ms = 0.; outcome = Skipped "manual" } ]

let%golden "JUnit" = Report.junit cases
  [@@is {|
    <?xml version="1.0" encoding="UTF-8"?>
    <testsuites tests="3" failures="1" time="0.021">
      <testsuite name="test/login.ml" package="http" tests="2" failures="1" skipped="1" time="0.020">
        <testcase name="login" classname="test/login.ml" file="test/login.ml" line="9" time="0.0200"><failure message="status 500">status 500
    body: &lt;html&gt;</failure></testcase>
        <testcase name="wipe" classname="test/login.ml" file="test/login.ml" line="20" time="0.0000"><skipped message="manual"/></testcase>
      </testsuite>
      <testsuite name="src/a.ml" package="unit" tests="1" failures="0" skipped="0" time="0.001">
        <testcase name="a &lt;b&gt; &amp; &quot;c&quot;" classname="src/a.ml" file="src/a.ml" line="3" time="0.0013"/>
      </testsuite>
    </testsuites>
    |}]
let%golden "JSON lines" = Report.jsonl cases
  [@@is {|
    {"tier":"unit","name":"a <b> & \"c\"","file":"src/a.ml","line":3,"ms":1.250,"outcome":"passed"}
    {"tier":"http","name":"login","file":"test/login.ml","line":9,"ms":20.000,"outcome":"failed","detail":"status 500\nbody: <html>"}
    {"tier":"http","name":"wipe","file":"test/login.ml","line":20,"ms":0.000,"outcome":"skipped","detail":"manual"}
    |}]
