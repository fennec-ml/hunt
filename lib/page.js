// What hunt puts into every page of a browser test, before the page's own scripts: finding elements, waiting inside the
// page (one round trip per wait, not one per look), acting like a person, and saying why a condition does not hold.
// Called with what selector.ml knows of roles: the elements that imply each, as CSS, and the roles that go by a heading.
((roles, holdsOthers) => {
  if (window.__hunt) return;

  // ── what the page logs ──
  const logs = [];
  const parent = (() => { try { return window.parent === window ? null : window.parent.__hunt; } catch { return null; } })();
  const log = (line) => { parent?.log(line); logs.push(String(line).slice(0, 300)); if (logs.length > 50) logs.shift(); };
  for (const level of ["error", "warn"]) {
    const original = console[level].bind(console);
    console[level] = (...args) => { log(`console.${level}: ${args.map(String).join(" ")}`); original(...args); };
  }
  // a script, a style sheet or a picture that did not load says so to itself only, so on the way down
  addEventListener("error", (e) => {
    if (e.message) log(`pageerror: ${e.message}`);
    else if (e.target?.tagName) log(`not loaded: ${e.target.src || e.target.href || e.target.tagName.toLowerCase()}`);
  }, true);
  addEventListener("securitypolicyviolation", (e) => log(`content security policy: ${e.violatedDirective} refuses ${e.blockedURI}`));
  addEventListener("unhandledrejection", (e) => log(`unhandledrejection: ${e.reason}`));

  // ── finding ──
  // CSS, and the ways a person names things: "text=Sign in", "label=Email", "button=Save", "row^=Ada", 'li:has-text("Ada")',
  // "nth=1", and "a >> b" for b inside a. Selector in selector.ml reads the same language for the HTML of a response.
  const squash = (s) => String(s ?? "").replace(/\s+/g, " ").trim();
  const unique = (l) => [...new Set(l)];

  // open shadow roots belong to the page like everything else; one that is there without a call is found when the page is parsed
  const shadows = [];
  const attach = Element.prototype.attachShadow;
  Element.prototype.attachShadow = function (options) { const r = attach.call(this, options); if (options?.mode === "open") shadows.push(r); return r; };
  const declared = () => { for (const e of document.querySelectorAll("*")) if (e.shadowRoot && !shadows.includes(e.shadowRoot)) shadows.push(e.shadowRoot); };
  addEventListener("DOMContentLoaded", declared);
  const above = (n) => n.parentNode ?? n.host ?? null;
  const inside = (outer, n) => { for (let p = above(n); p; p = above(p)) if (p === outer) return true; return false; };
  const query = (root, css) => {
    const found = [...root.querySelectorAll(css)];
    for (const s of shadows) if (s !== root && s.isConnected && inside(root, s.host.shadowRoot)) found.push(...s.querySelectorAll(css));
    return found;
  };
  // to look inside a frame is to look inside its document
  const entered = (e) => {
    if (e.tagName !== "IFRAME" && e.tagName !== "FRAME") return e;
    try { return e.contentDocument ?? e; } catch { return e; }
  };

  // "=" is the whole of it, "^" how it begins, "*" a part
  const fits = (how, name) => (s) => (how === "^" ? s.startsWith(name) : how === "*" ? s.includes(name) : s === name);
  const says = (e, fit) => fit(squash(e.textContent)) || (e.matches?.("input[type=submit],input[type=button]") && fit(e.value));
  const innermost = (l) => { const s = new Set(l); return l.filter((e) => !query(e, "*").some((c) => s.has(c))); };
  const byText = (root, text) => {
    const doc = root.nodeType === 9 ? root.documentElement : root;
    if (!doc) return [];
    const own = root.nodeType === 1 && says(root, text) ? [root] : [];
    return innermost([...own, ...query(root, "*").filter((e) => says(e, text) && !/^(SCRIPT|STYLE|HEAD|TITLE|HTML)$/.test(e.tagName))]);
  };
  const wording = (l) => {
    let s = "";
    const go = (n) => { for (const c of n.childNodes) c.nodeType === 3 ? (s += c.data) : /^(SELECT|TEXTAREA|SCRIPT)$/.test(c.tagName) || go(c); };
    go(l);
    return squash(s).replace(/\s*\*$/, "");
  };
  // what aria-labelledby points to says
  const pointed = (e) => {
    const ids = e.getAttribute("aria-labelledby")?.trim();
    return ids ? squash(ids.split(/\s+/).map((id) => e.getRootNode().getElementById?.(id)?.textContent ?? "").join(" ")) : "";
  };
  const byLabel = (root, fit) => {
    const labels = query(root, "label").filter((l) => fit(wording(l)));
    const own = (e) => [e.getAttribute("aria-label"), e.placeholder, pointed(e)].some((s) => s && fit(s));
    const named = query(root, "[aria-label],[placeholder],[aria-labelledby]").filter(own);
    return unique([...labels.map((l) => l.control).filter(Boolean), ...(root.nodeType === 1 && own(root) ? [root] : []), ...named]);
  };

  // the name a screen reader says
  const spoken = (e) => {
    let s = "";
    const go = (n) => {
      for (const c of n.childNodes) {
        if (c.nodeType === 3) { s += c.data; continue; }
        if (c.nodeType !== 1 || /^(SCRIPT|STYLE|SELECT|TEXTAREA)$/i.test(c.tagName) || c.getAttribute("aria-hidden") === "true") continue;
        const { display, visibility } = getComputedStyle(c), other = c.getAttribute("aria-label") ?? c.getAttribute("alt");
        if (display === "none" || visibility === "hidden") continue;
        const apart = other !== null || c.tagName === "BR" || !/^(inline|contents)$/.test(display);
        if (apart) s += " ";
        other !== null ? (s += other) : go(c);
        if (apart) s += " ";
      }
    };
    go(e.shadowRoot ?? e);
    return squash(s);
  };
  const nameOf = (role) => (e) => {
    const attr = (name) => squash(e.getAttribute(name));
    return pointed(e) || attr("aria-label") || (e.labels?.length ? wording(e.labels[0]) : "")
      || (e.tagName === "INPUT" && role === "button" ? squash(e.value) || { submit: "Submit", reset: "Reset" }[e.type] : "") || attr("alt")
      || (holdsOthers.includes(role) ? squash(query(e, "legend,caption,figcaption,summary,h1,h2,h3,h4,h5,h6")[0]?.textContent) : spoken(e))
      || attr("title") || attr("placeholder");
  };
  const byRole = (root, role, fit) => {
    const own = (e) => e.getAttribute("role")?.trim().split(/\s+/)[0], css = roles[role];
    const has = (e) => (own(e) ? own(e) === role : !!css && e.matches(css));
    const name = nameOf(role), found = query(root, `[role~="${CSS.escape(role)}"]` + (css ? "," + css : ""));
    return (root.nodeType === 1 ? [root, ...found] : found).filter((e) => has(e) && (!fit || fit(name(e))));
  };

  const quoted = /:has-text\(\s*("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')\s*\)/;
  // "x-card button": a space leads into a shadow root too
  const steps = (css) => (/[,>+~]/.test(css.replace(/\[[^\]]*\]|\([^)]*\)/g, "")) ? [] : css.match(/(?:\[[^\]]*\]|\([^)]*\)|[^\s[(])+/g) ?? []);
  const plain = (roots, css) => {
    const found = unique(roots.flatMap((r) => (/^[>+~]/.test(css) ? [...r.querySelectorAll(":scope " + css)] : query(r, css))));
    const parts = shadows.length && !found.length ? steps(css) : [];
    return parts.length > 1 ? parts.reduce((l, part) => unique(l.flatMap((r) => query(r, part))), roots) : found;
  };
  const byCss = (roots, css) => {
    const m = quoted.exec(css);
    if (!m) return plain(roots, css);
    const before = css.slice(0, m.index), after = css.slice(m.index + m[0].length), text = squash(m[1].slice(1, -1).replace(/\\(.)/g, "$1"));
    const found = byCss(roots, /(^|[\s>+~])$/.test(before) ? before + "*" : before).filter((e) => squash(e.textContent).includes(text));
    if (!after.trim()) return found;
    if (/^[\s>+~]/.test(after)) return byCss(found, after.trim());
    const own = /^(?:[^\s>+~([]|\([^)]*\)|\[[^\]]*\])+/.exec(after)?.[0] ?? "", rest = after.slice(own.length).trim();
    const kept = own.startsWith(":has-text") ? found.filter((e) => byCss([e.parentNode], e.tagName + own).includes(e)) : found.filter((e) => e.matches(own));
    return rest ? byCss(kept, rest) : kept;
  };
  // where a name begins, outside of brackets: li:has-text("a") button=Save
  const engine = (s) => {
    let depth = 0, quote = null;
    for (let i = 0; i < s.length; i++) {
      const c = s[i];
      if (quote) { if (c === quote) quote = null; }
      else if (depth && (c === '"' || c === "'")) quote = c;
      else if (c === "(" || c === "[") depth++;
      else if (c === ")" || c === "]") depth--;
      else if (!depth && (i === 0 || /\s/.test(s[i - 1]))) {
        const m = /^([a-z]+)([\^*]?)=(.*)$/s.exec(s.slice(i));
        if (m && (/^(text|label|role)$/.test(m[1]) || m[1] in roles)) return { css: s.slice(0, i).trim(), by: m[1], how: m[2], name: squash(m[3]) };
      }
    }
    return { css: s.trim() };
  };
  const stages = new Map();
  const parse = (selector) => {
    let known = stages.get(selector);
    if (!known) {
      known = selector.split(" >> ").map((s) => {
        const nth = /(?:^|\s+)nth=(-?\d+)\s*$/.exec(s);
        if (nth) s = s.slice(0, nth.index);
        return { ...engine(s), nth: nth ? +nth[1] : null };
      });
      stages.set(selector, known);
    }
    return known;
  };
  const all = (selector) => {
    let roots = [document];
    const look = ({ by, how, name }) => {
      const fit = fits(how, name);
      return by === "text" ? (r) => byText(r, fit) : by === "label" ? (r) => byLabel(r, fit) : by === "role" ? (r) => byRole(r, name) : (r) => byRole(r, by, fit);
    };
    for (const [i, stage] of parse(selector).entries()) {
      const { css, by, nth } = stage;
      if (i > 0) roots = roots.map(entered);
      if (css) roots = byCss(roots, css);
      if (by) roots = unique(roots.map(entered).flatMap(look(stage)));
      if (nth !== null) roots = [roots.at(nth)].filter(Boolean);
    }
    return roots;
  };

  // ── looking ──
  const hiddenBecause = (e) => {
    if (e.nodeType !== 1) return null;
    const s = getComputedStyle(e);
    if (s.display === "none") return ["hidden_display", "none"];
    if (s.visibility !== "visible") return ["hidden_visibility", s.visibility];
    if (parseFloat(s.opacity || "1") === 0) return ["hidden_opacity", ""];
    if (s.display === "contents") return [...e.children].some(visible) ? null : ["zero_size", ""];
    const r = e.getBoundingClientRect();
    return r.width === 0 || r.height === 0 ? ["zero_size", ""] : null;
  };
  const visible = (e) => !!e && !hiddenBecause(e);
  // of several, the first that can be seen: a menu for phones, hidden on this screen, is not what a person means
  const one = (selector) => { const l = all(selector); return l.length < 2 ? l[0] ?? null : l.find(visible) ?? l[0]; };
  // a box or a file field is often hidden behind its label; that is what a person clicks
  const usable = (e) => {
    if (e?.nodeType === 1 && getComputedStyle(e).display === "contents") return usable([...e.children].find(visible) ?? e.firstElementChild ?? null);
    return e?.labels?.length && !visible(e) ? [...e.labels].find(visible) ?? e : e;
  };
  const isOn = (e) => !!(e.checked ?? (e.getAttribute("aria-checked") === "true"));
  const disabled = (e) => !!e.closest?.(":disabled,[aria-disabled=true]");

  const centred = (e) => e.scrollIntoView({ behavior: "instant", block: "center", inline: "center" });
  const reaches = (e, top) => !!top && (top === e || inside(e, top));
  // where to click it, in its own document: the middle, or for a link that wraps, the middle of one of its lines
  const spot = (e) => {
    const root = e.getRootNode(), r = e.getBoundingClientRect(), middle = (b) => [b.left + b.width / 2, b.top + b.height / 2];
    for (const p of [middle(r), ...[...e.getClientRects()].map(middle)]) {
      let top = (root.elementFromPoint ? root : document).elementFromPoint(...p);
      while (top?.shadowRoot && top !== e) { const deeper = top.shadowRoot.elementFromPoint(...p); if (!deeper || deeper === top) break; top = deeper; }
      if (reaches(e, top)) return { at: p };
      e.__over = top;
    }
    return { over: e.__over ?? null };
  };
  // the same place in the window, through the frames around it
  const inWindow = (e, [x, y]) => {
    for (let w = e.ownerDocument.defaultView; w && w !== window; w = w.parent) {
      const f = w.frameElement, r = f.getBoundingClientRect(), s = getComputedStyle(f);
      x += r.left + parseFloat(s.borderLeftWidth) + parseFloat(s.paddingLeft); y += r.top + parseFloat(s.borderTopWidth) + parseFloat(s.paddingTop);
    }
    return { x, y };
  };
  const inView = (e) => { const r = e.getBoundingClientRect(), w = e.ownerDocument.defaultView; return r.bottom > 0 && r.right > 0 && r.top < w.innerHeight && r.left < w.innerWidth; };
  // still on its way: a transition or an animation that ends moves it or something around it
  const moving = (e) =>
    e.ownerDocument.getAnimations().some((a) => {
      const t = a.effect?.target;
      return a.playState === "running" && t && (t === e || inside(t, e)) && a.effect.getComputedTiming().endTime !== Infinity
        && a.effect.getKeyframes?.().some((k) => ["transform", "translate", "scale", "left", "top", "right", "bottom", "width", "height", "margin", "marginLeft", "marginTop"].some((p) => p in k));
    });
  const here = () => location.pathname + location.search;
  const text = (e) => squash(e.textContent);

  const wide = (sel) => (sel ? one(sel) : document.scrollingElement ?? document.documentElement);
  // what reaches over the right edge by itself: not in something that scrolls or cuts, and not because its parent does
  const sticksOut = (box) => {
    const left = box === document.scrollingElement ? 0 : box.getBoundingClientRect().left + box.clientLeft, edge = left + box.clientWidth + 1;
    const right = (e) => e.getBoundingClientRect().right + (box === document.scrollingElement ? scrollX : box.scrollLeft);
    const cut = (e) => { for (let p = e.parentElement; p && p !== box; p = p.parentElement) if (!/visible/.test(getComputedStyle(p).overflowX) && p !== document.body) return true; return false; };
    return query(box, "*").filter((e) => right(e) > edge && !(right(e.parentElement ?? box) > edge && e.parentElement !== box) && visible(e) && !cut(e))
      .slice(0, 4).map((e) => `${describe(e)} reaches ${Math.round(right(e) - left)} px${text(e) ? `: ${JSON.stringify(clip(text(e), 40))}` : ""}`);
  };

  // what a condition says, and for "actionable" also where to click
  const holds = (spec) => {
    const { kind, sel, arg, arg2 } = spec;
    switch (kind) {
      case "visible": return visible(one(sel));
      case "hidden": return !all(sel).some(visible);
      case "present": return all(sel).length > 0;
      case "detached": return all(sel).length === 0;
      case "text": { const e = one(sel); return !!e && (e.textContent.includes(arg) || text(e).includes(arg)); }
      case "text_is": { const e = one(sel); return !!e && text(e) === squash(arg); }
      case "text_not": { const e = one(sel); return !!e && !text(e).includes(squash(arg)); }
      case "texts": { const l = all(sel).filter(visible); return l.length === arg.length && l.every((e, i) => text(e) === squash(arg[i])); }
      case "value": return one(sel)?.value === arg;
      case "checked": return !!one(sel) && isOn(one(sel)) === arg;
      case "enabled": return !!one(sel) && !disabled(one(sel)) === arg;
      case "focused": { const e = one(sel); return !!e && e.getRootNode().activeElement === e; }
      case "in_view": { const e = one(sel); return visible(e) && inView(e); }
      case "style": { const e = one(sel); return !!e && getComputedStyle(e).getPropertyValue(arg) === arg2; }
      case "attr": return one(sel)?.getAttribute(arg) === arg2;
      case "count": return all(sel).length === arg;
      case "url": return here().includes(sel);
      case "url_is": return here() === sel || here() + location.hash === sel;
      case "actionable": {
        const e = usable(one(sel));
        if (!visible(e) || disabled(e) || moving(e)) return false;
        let s = spot(e);
        if (!s.at || !inView(e)) { centred(e); s = spot(e); }
        return s.at ? inWindow(e, s.at) : false;
      }
      case "fits": { const e = wide(sel); return !!e && e.scrollWidth - e.clientWidth <= 1; }
      case "quiet": return logs.length === 0;
      case "js": try { return truth(spec); } catch { return false; }
    }
    return false;
  };

  // ── explaining ──
  const clip = (s, n) => (s.length > n ? s.slice(0, n - 3) + "..." : s);
  const describe = (e) => {
    const classes = typeof e.className === "string" && e.className.trim() ? "." + e.className.trim().split(/\s+/).join(".") : "";
    return `<${e.tagName.toLowerCase()}${e.id ? "#" + e.id : ""}${classes}>`;
  };
  const tryAll = (selector) => { try { return all(selector); } catch { return []; } };
  // the longer the prefix of the selector, the fewer elements: which part is the first to find none
  const probe = (selector) => {
    const parts = selector.trim().split(/\s+/);
    return parts.length < 2 || quoted.test(selector) ? [] : parts.map((p, i) => [parts.slice(0, i + 1).join(" "), p]).filter(([, p]) => p !== ">>" && p !== ">").map(([p]) => [p, tryAll(p).length > 0]);
  };
  // those there are with the role that was asked for
  const others = (selector) => {
    const { by } = parse(selector).at(-1);
    if (!(by in roles)) return null;
    const names = byRole(document, by).filter(visible).map(nameOf(by)).filter(Boolean);
    return names.length ? `each ${by} there is: ${names.slice(0, 12).map((n) => JSON.stringify(n)).join(", ")}` : `there is no ${by} with a name`;
  };
  const why = (spec) => {
    const { kind, sel, arg, arg2 } = spec;
    if (kind === "url" || kind === "url_is") return ["url_mismatch", here()];
    if (kind === "quiet") return ["logged", ""];
    if (kind === "fits" && wide(sel)) {
      const e = wide(sel);
      return ["too_wide", [`${sel ? describe(e) : "the window"} is ${e.clientWidth} px wide, what is in it ${e.scrollWidth} px`, ...sticksOut(e)].join("\n")];
    }
    if (kind === "js") {
      if (spec.promised) return spec.promised.error ? ["js_threw", spec.promised.error] : ["js_false", ""];
      try { (0, eval)(sel); return ["js_false", ""]; } catch (err) { return ["js_threw", String(err?.message ?? err)]; }
    }
    const found = all(sel), e = one(sel);
    if (kind === "count") return ["wrong_count", String(found.length)];
    if (kind === "texts") return ["texts_mismatch", found.filter(visible).map(text)];
    if (!e) {
      const frames = query(document, "iframe,frame"), i = frames.findIndex((_, i) => tryAll(`iframe,frame nth=${i} >> ${sel}`).length > 0);
      return i < 0 ? ["no_match", others(sel) ?? ""] : ["in_frame", `${frames[i].tagName.toLowerCase()}${frames.length > 1 ? ` nth=${i}` : ""} >> ${sel}`];
    }
    switch (kind) {
      case "hidden": return ["still_visible", ""];
      case "detached": return ["still_present", String(found.length)];
      case "text": case "text_is": case "text_not": return ["text_mismatch", text(e)];
      case "value": return ["value_mismatch", e.value == null ? null : String(e.value)];
      case "checked": return ["checked_mismatch", String(isOn(e))];
      case "enabled": return [arg ? "disabled" : "still_enabled", ""];
      case "focused": { const a = e.getRootNode().activeElement; return ["not_focused", a && a !== document.body ? describe(a) : ""]; }
      case "style": return ["style_mismatch", getComputedStyle(e).getPropertyValue(arg)];
      case "attr": { const v = e.getAttribute(arg); return v === null ? ["attr_absent", ""] : ["attr_mismatch", v]; }
    }
    const u = usable(e), hidden = hiddenBecause(u);
    if (hidden) return hidden;
    if (kind === "in_view") return ["out_of_view", ""];
    if (disabled(u)) return ["disabled", ""];
    if (moving(u)) return ["moving", ""];
    const { at, over } = spot(u);
    return over ? ["covered", describe(over)] : ["not_hit_testable", ""];
  };
  // the first of several was looked at: is it another that was meant?
  const other = ({ kind, sel, arg }) => {
    if (kind !== "text" && kind !== "text_is") return null;
    const at = all(sel).findIndex((e) => (kind === "text" ? text(e).includes(squash(arg)) : text(e) === squash(arg)));
    return at < 0 ? null : at + 1;
  };
  const answered = () => { const s = performance.getEntriesByType("navigation")[0]?.responseStatus; return s >= 400 ? `, answered ${s}` : ""; };
  const explain = (spec) => {
    const css = !["url", "url_is", "js", "quiet"].includes(spec.kind) && spec.sel !== "";
    let answer;
    try { answer = why(spec); } catch (err) { answer = ["bad_selector", String(err?.message ?? err)]; }
    const [reason, arg] = answer, found = css ? tryAll(spec.sel) : [], e = found.length > 1 ? found.find(visible) ?? found[0] : found[0];
    return { reason, arg, matched: css ? found.length : -1, outerHtml: e?.outerHTML ? clip(squash(e.outerHTML), 200) : null, other: found.length > 1 ? other(spec) : null,
             probe: css && !found.length && !arg ? probe(spec.sel) : [], url: here(), ready: document.readyState + answered(), logs: logs.slice(-8) };
  };

  // Looks when the document changes, and on every frame for what changes without it: layout, the address, a script's state.
  // A selector that is none is no reason to wait.
  // A promise is asked for its answer, and once that is no, again.
  const truth = (spec) => {
    if (spec.promised?.open) return false;
    if (spec.promised?.value) return true;
    const v = (0, eval)(spec.sel);
    if (typeof v?.then !== "function") return !!v;
    spec.promised = { ...spec.promised, open: true };
    v.then((value) => { spec.promised = { value }; }, (err) => { spec.promised = { error: String(err?.message ?? err) }; });
    return false;
  };

  // On a slow machine a wait goes on after its time ([again]), and so does a promise that is still open: what a script does is not
  // done twice.
  let last = null;
  const wait = (spec, ms, again) => new Promise((resolve) => {
    if (again && last?.kind === spec.kind && last.sel === spec.sel) spec = last;
    last = spec;
    const yes = (h) => ({ ok: true, at: h === true ? null : h }), no = () => ({ ok: false, diag: explain(spec) });
    const now = () => { try { return holds(spec); } catch { return null; } };
    const first = now();
    if (first) return resolve(yes(first));
    if (first === null && document.readyState !== "loading") return resolve(no());
    let frame = 0, timer = 0, observer = null;
    const finish = (r) => { observer.disconnect(); cancelAnimationFrame(frame); clearTimeout(timer); resolve(r); };
    const look = () => { const h = now(); if (h) finish(yes(h)); return !!h; };
    const tick = () => { if (!look()) frame = requestAnimationFrame(tick); };
    observer = new MutationObserver(look);
    observer.observe(document, { childList: true, subtree: true, attributes: true, characterData: true });
    frame = requestAnimationFrame(tick);
    timer = setTimeout(() => { const h = now(); finish(h ? yes(h) : { ...no(), late: true }); }, ms);
  });

  // ── acting; the mouse and the keyboard are the browser's own ──
  // The page may move between the look and the click. So the click is watched on its way in: one that would hit something
  // else is swallowed, and hunt aims again.
  const mouse = ["pointerdown", "mousedown", "pointerup", "mouseup", "click", "auxclick", "dblclick", "contextmenu"];
  let shot = null;
  const aim = async (selector, ms) => {
    const r = await wait({ kind: "actionable", sel: selector }, ms);
    if (!r.ok) return r;
    const e = usable(one(selector)), w = e.ownerDocument.defaultView, of = all(selector).length;
    const watch = (event) => {
      if (!event.isTrusted) return;
      shot.hit ??= reaches(e, event.composedPath()[0]);
      if (!shot.hit) { event.preventDefault(); event.stopImmediatePropagation(); }
    };
    landed();
    shot = { hit: null, stop: () => mouse.forEach((m) => w.removeEventListener(m, watch, true)) };
    mouse.forEach((m) => w.addEventListener(m, watch, true));
    return { ...r, of };
  };
  const landed = () => { const s = shot; s?.stop(); shot = null; return s?.hit !== false; };

  const changed = (e) => { e.dispatchEvent(new Event("input", { bubbles: true, composed: true })); e.dispatchEvent(new Event("change", { bubbles: true })); };

  // through the prototype's setter, so a framework that watches the property sees the change as typed
  const setValue = (e, value) => {
    const setter = Object.getOwnPropertyDescriptor(Object.getPrototypeOf(e), "value")?.set;
    setter ? setter.call(e, value) : (e.value = value);
  };
  const fill = (selector, value) => {
    const e = one(selector);
    if (!e) return true;
    e.focus();
    if (e.tagName === "SELECT") {
      const options = [...e.options], label = (o) => squash(o.textContent);
      const o = options.find((o) => o.value === value) ?? options.find((o) => label(o) === value);
      if (!o) return { options: options.map((o) => (label(o) === o.value ? label(o) : `${label(o)} (value ${o.value})`)) };
      setValue(e, o.value);
    } else if (e.isContentEditable) e.textContent = value;
    else if (!("value" in e)) return { refused: `${describe(e)} is not a field` };
    else if (/^(checkbox|radio|file)$/.test(e.type)) return { refused: `a ${e.type} takes no text; ${e.type === "file" ? "upload" : "check or click"} is for it` };
    else if (e.readOnly) return { refused: `${describe(e)} is read-only` };
    else {
      const before = e.value;
      setValue(e, value);
      // a date, a number or a colour in another notation: the browser leaves the field empty
      if (e.value !== value && value !== "" && e.value !== value.replace(/\r\n?/g, "\n") && /^(date|time|datetime-local|month|week|number|color|range)$/.test(e.type)) {
        const like = { date: "2026-01-31", time: "09:30", "datetime-local": "2026-01-31T09:30", month: "2026-01", week: "2026-W05", number: "12.5", color: "#ff0000", range: "50" }[e.type];
        setValue(e, before);
        return { refused: `a field of type ${e.type} does not take this; write it like ${like}` };
      }
    }
    changed(e);
    return true;
  };
  const upload = (selector, files) => {
    const e = one(selector), transfer = new DataTransfer();
    for (const [name, type, base64] of files) transfer.items.add(new File([bytes(base64)], name, { type }));
    e.files = transfer.files;
    changed(e);
    return true;
  };
  // ── the clipboard: the page's own, so that no test sees another's, or the user's ──
  let copied = "";
  if (navigator.clipboard) {
    const plain = async (items) => { for (const i of items) if (i.types.includes("text/plain")) return (await i.getType("text/plain")).text(); return ""; };
    const own = {
      writeText: async (s) => { copied = String(s); }, readText: async () => copied, write: async (items) => { copied = await plain(items); },
      read: async () => [new ClipboardItem({ "text/plain": new Blob([copied], { type: "text/plain" }) })],
    };
    for (const [name, value] of Object.entries(own)) Object.defineProperty(navigator.clipboard, name, { value, configurable: true, writable: true });
  }
  const chosen = () => { const e = document.activeElement; return e && "selectionStart" in e && e.selectionStart !== null ? e.value.slice(e.selectionStart, e.selectionEnd) : String(getSelection()); };
  for (const kind of ["copy", "cut"]) addEventListener(kind, (e) => {
    if (e.defaultPrevented) { copied = e.clipboardData.getData("text/plain"); e.clipboardData.clearData(); return; }
    copied = chosen();
    e.preventDefault();
    if (kind === "cut") document.execCommand("delete");
  });
  const insert = (s) => {
    const clipboardData = new DataTransfer();
    clipboardData.setData("text/plain", s);
    let e = document.activeElement ?? document.body;
    while (e.shadowRoot?.activeElement) e = e.shadowRoot.activeElement;
    if (e.dispatchEvent(new ClipboardEvent("paste", { clipboardData, bubbles: true, cancelable: true, composed: true }))) document.execCommand("insertText", false, s);
    return true;
  };
  addEventListener("paste", (e) => { if (e.isTrusted) { e.preventDefault(); e.stopImmediatePropagation(); insert(copied); } }, true);
  const paste = (selector, s) => insert(s);

  // ── what goes over sockets ──
  // Offline cuts requests off, but not a socket that is open; so it is lost here, as a lost one looks to its page.
  const sockets = new Set(), lost = new WeakSet();
  let online = true;
  window.WebSocket = new Proxy(WebSocket, {
    construct(Real, [address, ...rest], target) {
      const s = Reflect.construct(Real, [online ? address : "ws://127.0.0.1:9", ...rest], target);
      sockets.add(s);
      s.addEventListener("close", (e) => { sockets.delete(s); if (lost.has(s) && e.isTrusted) e.stopImmediatePropagation(); });
      return s;
    },
  });
  const connected = (on) => {
    online = on;
    if (on) return true;
    for (const s of [...sockets]) {
      lost.add(s); sockets.delete(s); s.close();
      Object.defineProperty(s, "readyState", { value: 3 });
      s.dispatchEvent(new Event("error"));
      s.dispatchEvent(new CloseEvent("close", { code: 1006, wasClean: false }));
    }
    return true;
  };
  const messages = [];
  let back = null; // what is to wait, and what does
  const send = WebSocket.prototype.send;
  WebSocket.prototype.send = function (data) {
    const s = typeof data === "string" ? data : "";
    if (s) { messages.push(s); if (messages.length > 1000) messages.shift(); }
    if (back && this.readyState === 1 && (back.only === null || s.includes(back.only))) back.waiting.push([this, data]);
    else send.call(this, data);
  };
  const holdBack = (only) => { back = { only, waiting: [] }; return true; };
  const sendOff = () => { const waiting = back?.waiting ?? []; back = null; for (const [socket, data] of waiting) if (socket.readyState === 1) send.call(socket, data); return true; };

  // as if another tab were in front
  const hide = (hidden) => {
    Object.defineProperty(document, "hidden", { value: hidden, configurable: true });
    Object.defineProperty(document, "visibilityState", { value: hidden ? "hidden" : "visible", configurable: true });
    document.dispatchEvent(new Event("visibilitychange", { bubbles: true }));
    return true;
  };

  // true if done: the page's own dragging, by events; else the mouse has to do it, and this is from where to where
  const drag = (source, target) => {
    const from = one(source), to = one(target);
    centred(from);
    if (!from.closest?.("[draggable=true]")) {
      const middle = (e) => { const r = e.getBoundingClientRect(); return inWindow(e, [r.left + r.width / 2, r.top + r.height / 2]); };
      return { from: middle(from), to: middle(to) };
    }
    const dataTransfer = new DataTransfer();
    const fire = (e, type) => {
      const r = e.getBoundingClientRect();
      e.dispatchEvent(new DragEvent(type, { bubbles: true, cancelable: true, composed: true, dataTransfer, clientX: r.left + r.width / 2, clientY: r.top + r.height / 2 }));
    };
    fire(from, "dragstart"); fire(to, "dragenter"); fire(to, "dragover"); fire(to, "drop"); fire(from, "dragend");
    return true;
  };
  // the cursor goes to the end, where one goes on writing
  const focus = (selector) => {
    const e = one(selector);
    if (!inView(e)) centred(e);
    if (e.getRootNode().activeElement === e) return true;
    e.focus({ preventScroll: true });
    if (e.isContentEditable) { const s = getSelection(); s.selectAllChildren(e); s.collapseToEnd(); }
    else if (/^(text|search|url|tel|password|textarea)$/.test(e.type)) e.setSelectionRange(e.value.length, e.value.length);
    return true;
  };
  const blur = (selector) => { one(selector)?.blur(); return true; };
  const scrollTo = (selector) => { centred(one(selector)); return true; };
  const isChecked = (selector) => { const e = one(selector); return e ? isOn(e) : null; };

  // ── pictures ──
  const bytes = (base64) => Uint8Array.from(atob(base64), (c) => c.charCodeAt(0));
  let veiled = [];
  const still = async (full, selector, hiding) => {
    if (!document.getElementById("__hunt_still")) {
      const style = document.createElement("style");
      style.id = "__hunt_still";
      style.textContent = "*,*::before,*::after{animation:none!important;transition:none!important;caret-color:transparent!important}";
      document.documentElement.append(style);
    }
    if (hiding) for (const e of all(hiding)) if (e.style.visibility !== "hidden") { veiled.push([e, e.style.visibility]); e.style.visibility = "hidden"; }
    await document.fonts.ready;
    const root = document.documentElement;
    if (!selector) return full ? { x: 0, y: 0, width: root.clientWidth, height: Math.max(root.scrollHeight, root.clientHeight), scale: 1 } : null;
    const e = one(selector);
    centred(e);
    const r = e.getBoundingClientRect();
    return { x: r.x + scrollX, y: r.y + scrollY, width: r.width, height: r.height, scale: 1 };
  };
  const unfrozen = () => { document.getElementById("__hunt_still")?.remove(); for (const [e, was] of veiled) e.style.visibility = was; veiled = []; return true; };
  // the share of pixels a person would see differ, and a picture of them: red over the faded original
  const difference = async (before, after) => {
    const [a, b] = await Promise.all([before, after].map((p) => createImageBitmap(new Blob([bytes(p)], { type: "image/png" }))));
    const width = Math.max(a.width, b.width), height = Math.max(a.height, b.height);
    const context = () => new OffscreenCanvas(width, height).getContext("2d", { willReadFrequently: true });
    const pixels = (image) => { const c = context(); c.drawImage(image, 0, 0); return c.getImageData(0, 0, width, height); };
    const x = pixels(a).data, y = pixels(b).data, out = context(), picture = out.createImageData(width, height), z = picture.data;
    let count = 0;
    for (let i = 0; i < x.length; i += 4) {
      const [r, g, bl, al] = [x[i] - y[i], x[i + 1] - y[i + 1], x[i + 2] - y[i + 2], x[i + 3] - y[i + 3]];
      const differs = 0.3 * r * r + 0.59 * g * g + 0.11 * bl * bl + al * al > 64;
      const grey = 200 + (x[i] + x[i + 1] + x[i + 2]) / 14;
      if (differs) count++;
      z[i] = differs ? 230 : grey; z[i + 1] = differs ? 0 : grey; z[i + 2] = differs ? 40 : grey; z[i + 3] = 255;
    }
    out.putImageData(picture, 0, 0);
    const png = new Uint8Array(await (await out.canvas.convertToBlob({ type: "image/png" })).arrayBuffer());
    let text = "";
    for (let i = 0; i < png.length; i += 8192) text += String.fromCharCode(...png.subarray(i, i + 8192));
    return { share: count / (width * height), png: btoa(text) };
  };

  // ── time ──
  // Another time of day: Date stands still, or goes on that far from the real one; timers go on. advance moves Date, and what was to happen meanwhile happens in its order.
  let advance = () => { if (location.href !== "about:blank") throw new Error("the clock is running; at_time comes first, before goto"); };
  const clock = (start, goes) => {
    const Real = Date, real = { setTimeout, setInterval, clearTimeout, clearInterval }, w = window;
    let from = start, last = 1 << 30; // the time, or how far it is from the real one
    const now = () => goes ? Math.floor(Real.now() + from) : from, set = (t) => { from = goes ? t - Real.now() : t; };
    const timers = new Map(); // due by the stopped clock; the real one runs them too, after the same wait
    const Fake = function Date(...a) {
      return new.target ? Reflect.construct(Real, a.length ? a : [now()], new.target === Fake ? Real : new.target) : new Real(now()).toString();
    };
    Object.setPrototypeOf(Fake, Real);
    Fake.prototype = Real.prototype;
    Real.prototype.constructor = Fake;
    Fake.now = now;
    w.Date = Fake;
    const run = (t) => {
      if (t.every !== null) { t.due = now() + Math.max(t.every, 1); arm(t); } else timers.delete(t.id);
      typeof t.f === "function" ? t.f.apply(w, t.args) : (0, eval)(t.f);
    };
    const arm = (t) => { real.clearTimeout.call(w, t.real); t.real = real.setTimeout.call(w, () => run(t), Math.max(0, t.due - now())); };
    const add = (every) => (f, ms, ...args) => {
      const d = Math.max(0, +ms || 0), t = { id: ++last, f, args, due: now() + d, every: every ? d : null };
      timers.set(t.id, t); arm(t);
      return t.id;
    };
    const drop = (id) => { const t = timers.get(+id); if (t) { real.clearTimeout.call(w, t.real); timers.delete(+id); } else real.clearTimeout.call(w, id); };
    w.setTimeout = add(false); w.setInterval = add(true); w.clearTimeout = drop; w.clearInterval = drop;
    advance = async (ms) => {
      const end = now() + ms;
      for (;;) {
        const t = [...timers.values()].filter((t) => t.due <= end).sort((a, b) => a.due - b.due || a.id - b.id)[0];
        if (!t) break;
        set(Math.max(now(), t.due));
        try { run(t); } catch (err) { reportError(err); }
        await null;
      }
      set(end);
      timers.forEach(arm);
      return true;
    };
  };

  const read = (selector, what, name) => { const e = one(selector); return e ? (what === "attr" ? e.getAttribute(name) : e[what]) ?? null : null; };
  const readAll = (selector) => all(selector).map(text);
  const count = (selector) => all(selector).length;
  Object.defineProperty(window, "__hunt", {
    value: { wait, aim, landed, clock, advance: (ms) => advance(ms), fill, upload, drag, focus, blur, scrollTo, isChecked, read, readAll, count, log, still, unfrozen, difference,
             paste, copied: () => copied, sent: () => messages, holdBack, sendOff, hide, connected },
  });
})
