#!/usr/bin/env bash
# The browser tests of running.sh with Playwright, each file with its own instance of the same server, in turns with hunt's.
#   bench/others_browser.sh [files] [rounds]      (default 24 3; `npm install -g playwright` and its Chromium must be there)
set -euo pipefail
FILES=${1:-24} ROUNDS=${2:-3}
. "$(dirname "$0")/common.sh"

echo '(lang dune 3.17)' > dune-project
mkdir app browser playwright
cp "$root/test/live/app/server.ml" app/; echo '(executable (name server) (libraries hunt))' > app/dune
echo '(library (name browser) (libraries hunt) (inline_tests (deps ../app/server.exe)) (preprocess (pps hunt.ppx)))' > browser/dune
echo 'let () = Hunt.app (Hunt.App.command (fun port -> [ "../app/server.exe"; string_of_int port ]))' > browser/site.ml
for f in $(seq "$FILES"); do
  for t in 1 2 3 4 5 6; do
    echo "let%browser \"$f.$t\" = fun page -> Hunt.Browser.(page |> goto \"/shop\" |> click \"text=Add to cart\" |> expect_text \".count\" \"1\" |> fill \"[name=name]\" \"ada\" |> goto \"/login\" |> expect_visible \"button\" |> ignore)"
  done > "browser/t${f}_test.ml"
  cat > "playwright/t$f.spec.js" <<JS
const { test, expect } = require("playwright/test");
const { spawn } = require("node:child_process");
const at = "http://127.0.0.1:" + (21000 + $f);
let app;
test.use({ baseURL: at });
test.beforeAll(async () => {
  app = spawn("$w/_build/default/app/server.exe", [String(21000 + $f)]);
  for (;;) try { await fetch(at + "/shop"); break; } catch { await new Promise((go) => setTimeout(go, 5)); }
});
test.afterAll(() => app.kill());
for (let t = 1; t <= 6; t++) test("$f." + t, async ({ page }) => {
  await page.goto("/shop");
  await page.getByText("Add to cart").click();
  await expect(page.locator(".count")).toHaveText("1");
  await page.fill("[name=name]", "ada");
  await page.goto("/login");
  await expect(page.locator("button")).toBeVisible();
});
JS
done
dune build ./app/server.exe ./browser/.browser.inline-tests/inline-test-runner.exe
export NODE_PATH="$(npm root -g)"
runner="$w/_build/default/browser/.browser.inline-tests/inline-test-runner.exe"
hunt() { (cd "$w/_build/default/browser" && "$runner" "$@"); }
others() { (cd "$w/playwright" && playwright test --reporter=dot "$@"); }
hunt --only-file t1_test >/dev/null; others t1.spec.js >/dev/null # the first start is the system's time

echo "$FILES files, $((FILES * 6)) tests of six steps"
for _ in $(seq "$ROUNDS"); do
  printf 'hunt %6s s   Playwright %6s s   with 4 workers %6s s   with one %6s s\n' \
    "$(seconds hunt)" "$(seconds others)" "$(seconds others --workers=4)" "$(seconds others --workers=1)"
done
