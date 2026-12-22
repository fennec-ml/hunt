// What hunt puts into every page of a browser test, before the page's own scripts: finding elements, waiting inside the
// page (one round trip per wait, not one per look), acting like a person, and saying why a condition does not hold.
(() => {
  if (window.__hunt) return;

  // ── what the page logs ──
  const logs = [];
  const log = (line) => { logs.push(String(line).slice(0, 300)); if (logs.length > 50) logs.shift(); };
  for (const level of ["error", "warn"]) {
    const original = console[level].bind(console);
    console[level] = (...args) => { log(`console.${level}: ${args.map(String).join(" ")}`); original(...args); };
  }
  addEventListener("error", (e) => { if (e.message) log(`pageerror: ${e.message}`); });
  addEventListener("unhandledrejection", (e) => log(`unhandledrejection: ${e.reason}`));

  // ── finding ──
  // CSS, and two ways a person names things, alone or after a CSS scope: "text=Sign in" and "label=Email".
  const squash = (s) => String(s ?? "").replace(/\s+/g, " ").trim();
  const byText = (root, text) => {
    const has = (e) => squash(e.textContent) === text || (e.matches("input[type=submit],input[type=button]") && e.value === text);
    const all = [...root.querySelectorAll("*")].filter((e) => !/^(SCRIPT|STYLE|HEAD|TITLE)$/.test(e.tagName) && has(e));
    return all.filter((e) => !all.some((other) => other !== e && e.contains(other)));
  };
  const byLabel = (root, text) => {
    const labels = [...root.querySelectorAll("label")].filter((l) => squash(l.textContent).replace(/\s*\*$/, "") === text);
    const named = [...root.querySelectorAll("[aria-label],[placeholder]")].filter((e) => e.getAttribute("aria-label") === text || e.placeholder === text);
    return [...labels.map((l) => l.control).filter(Boolean), ...named];
  };
  const all = (selector) => {
    try {
      const m = /^(.*?)\s*\b(text|label)=(.*)$/s.exec(selector);
      if (!m || m[1].endsWith("[")) return [...document.querySelectorAll(selector)];
      const roots = m[1] ? [...document.querySelectorAll(m[1])] : [document];
      return [...new Set(roots.flatMap((r) => (m[2] === "text" ? byText : byLabel)(r, squash(m[3]))))];
    } catch { return []; }
  };
  const one = (selector) => all(selector)[0] ?? null;

  // ── looking ──
  const hiddenBecause = (e) => {
    const s = getComputedStyle(e);
    if (s.display === "none") return ["hidden_display", "none"];
    if (s.visibility !== "visible") return ["hidden_visibility", s.visibility];
    if (parseFloat(s.opacity || "1") === 0) return ["hidden_opacity", ""];
    const r = e.getBoundingClientRect();
    return r.width === 0 || r.height === 0 ? ["zero_size", ""] : null;
  };
  const visible = (e) => !!e && !hiddenBecause(e);
  const centred = (e) => e.scrollIntoView({ behavior: "instant", block: "center", inline: "center" });
  const onTop = (e) => {
    const r = e.getBoundingClientRect();
    return document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2);
  };
  const reaches = (e, top) => !!top && (top === e || e.contains(top) || top.contains(e));
  const here = () => location.pathname + location.search;

  const holds = ({ kind, sel, arg, arg2 }) => {
    switch (kind) {
      case "visible": return visible(one(sel));
      case "hidden": return !visible(one(sel));
      case "present": return all(sel).length > 0;
      case "detached": return all(sel).length === 0;
      case "text": return !!one(sel) && one(sel).textContent.includes(arg);
      case "value": return one(sel)?.value === arg;
      case "checked": return !!one(sel) && !!one(sel).checked === arg;
      case "attr": return one(sel)?.getAttribute(arg) === arg2;
      case "count": return all(sel).length === arg;
      case "url": return here().includes(sel);
      case "actionable": {
        const e = one(sel);
        if (!visible(e) || e.disabled) return false;
        if (!reaches(e, onTop(e))) centred(e);
        return reaches(e, onTop(e));
      }
      case "quiet": return logs.length === 0;
      case "js": try { return !!(0, eval)(sel); } catch { return false; }
    }
    return false;
  };

  // ── explaining ──
  const clip = (s, n) => (s.length > n ? s.slice(0, n - 3) + "..." : s);
  const describe = (e) => {
    const classes = typeof e.className === "string" && e.className.trim() ? "." + e.className.trim().split(/\s+/).join(".") : "";
    return `<${e.tagName.toLowerCase()}${e.id ? "#" + e.id : ""}${classes}>`;
  };
  // the longer the prefix of the selector, the fewer elements: which part is the first to find none
  const probe = (selector) => {
    const parts = selector.trim().split(/\s+/);
    return parts.length < 2 ? [] : parts.map((_, i) => { const p = parts.slice(0, i + 1).join(" "); return [p, all(p).length > 0]; });
  };
  const why = ({ kind, sel, arg }) => {
    if (kind === "url") return ["url_mismatch", here()];
    if (kind === "quiet") return ["logged", ""];
    if (kind === "js") { try { (0, eval)(sel); return ["js_false", ""]; } catch (err) { return ["js_threw", String(err?.message ?? err)]; } }
    const found = all(sel), e = found[0];
    if (kind === "count") return ["wrong_count", String(found.length)];
    if (!e) return ["no_match", ""];
    switch (kind) {
      case "hidden": return ["still_visible", ""];
      case "detached": return ["still_present", String(found.length)];
      case "text": return ["text_mismatch", squash(e.textContent)];
      case "value": return ["value_mismatch", e.value == null ? null : String(e.value)];
      case "checked": return ["checked_mismatch", String(!!e.checked)];
      case "attr": { const v = e.getAttribute(arg); return v === null ? ["attr_absent", ""] : ["attr_mismatch", v]; }
    }
    const hidden = hiddenBecause(e);
    if (hidden) return hidden;
    if (e.disabled) return ["disabled", ""];
    const top = onTop(e);
    return top ? ["covered", describe(top)] : ["not_hit_testable", ""];
  };
  const explain = (spec) => {
    const css = spec.kind !== "url" && spec.kind !== "js" && spec.kind !== "quiet";
    const [reason, arg] = why(spec), found = css ? all(spec.sel) : [];
    return { reason, arg, matched: css ? found.length : -1, outerHtml: found[0] ? clip(squash(found[0].outerHTML), 200) : null,
             probe: css ? probe(spec.sel) : [], url: here(), ready: document.readyState, logs: logs.slice(-8) };
  };

  // Looks when the document changes, and on every frame for what changes without it: layout, the address, a script's state.
  const wait = (spec, ms) => new Promise((resolve) => {
    if (holds(spec)) return resolve({ ok: true });
    let frame = 0, timer = 0, observer = null;
    const finish = (r) => { observer.disconnect(); cancelAnimationFrame(frame); clearTimeout(timer); resolve(r); };
    const look = () => { if (holds(spec)) { finish({ ok: true }); return true; } return false; };
    const tick = () => { if (!look()) frame = requestAnimationFrame(tick); };
    observer = new MutationObserver(look);
    observer.observe(document, { childList: true, subtree: true, attributes: true, characterData: true });
    frame = requestAnimationFrame(tick);
    timer = setTimeout(() => finish(holds(spec) ? { ok: true } : { ok: false, diag: explain(spec) }), ms);
  });

  // ── acting ──
  const changed = (e) => { e.dispatchEvent(new Event("input", { bubbles: true })); e.dispatchEvent(new Event("change", { bubbles: true })); };

  // everything a mouse click sends, in its order; the last one does what clicking does
  const click = (selector) => {
    const e = one(selector);
    if (!e) return false;
    const r = e.getBoundingClientRect();
    const at = { bubbles: true, cancelable: true, composed: true, view: window, clientX: r.left + r.width / 2, clientY: r.top + r.height / 2 };
    const mouse = (type, buttons) => e.dispatchEvent(new MouseEvent(type, { ...at, buttons, detail: 1 }));
    const pointer = (type, buttons) => e.dispatchEvent(new PointerEvent(type, { ...at, buttons, pointerId: 1, isPrimary: true, pointerType: "mouse" }));
    pointer("pointerover", 0); mouse("mouseover", 0); pointer("pointermove", 0); mouse("mousemove", 0);
    pointer("pointerdown", 1);
    if (mouse("mousedown", 1)) e.focus?.({ preventScroll: true });
    pointer("pointerup", 0); mouse("mouseup", 0);
    e.click ? e.click() : mouse("click", 0);
    return true;
  };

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
    else setValue(e, value);
    changed(e);
    return true;
  };
  const upload = (selector, name, type, base64) => {
    const e = one(selector), files = new DataTransfer();
    files.items.add(new File([bytes(base64)], name, { type }));
    e.files = files.files;
    changed(e);
    return true;
  };
  const drag = (source, target) => {
    const from = one(source), to = one(target), dataTransfer = new DataTransfer();
    const fire = (e, type) => e.dispatchEvent(new DragEvent(type, { bubbles: true, cancelable: true, dataTransfer }));
    centred(from);
    fire(from, "dragstart"); fire(to, "dragenter"); fire(to, "dragover"); fire(to, "drop"); fire(from, "dragend");
    return true;
  };
  const focus = (selector) => { const e = one(selector); centred(e); e.focus(); return true; };

  // ── pictures ──
  const bytes = (base64) => Uint8Array.from(atob(base64), (c) => c.charCodeAt(0));
  const still = async (selector) => {
    if (!document.getElementById("__hunt_still")) {
      const style = document.createElement("style");
      style.id = "__hunt_still";
      style.textContent = "*,*::before,*::after{animation:none!important;transition:none!important;caret-color:transparent!important}";
      document.documentElement.append(style);
    }
    await document.fonts.ready;
    if (!selector) return null;
    const e = one(selector);
    centred(e);
    const r = e.getBoundingClientRect();
    return { x: r.x + scrollX, y: r.y + scrollY, width: r.width, height: r.height, scale: 1 };
  };
  const moving = () => { document.getElementById("__hunt_still")?.remove(); return true; };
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

  const read = (selector, what, name) => { const e = one(selector); return e ? (what === "attr" ? e.getAttribute(name) : e[what]) ?? null : null; };
  const count = (selector) => all(selector).length;
  Object.defineProperty(window, "__hunt", { value: { wait, click, fill, upload, drag, focus, read, count, still, moving, difference } });
})();
