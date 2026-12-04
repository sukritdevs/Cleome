/* Cleome — app shell behaviour
 * theme (light/dark), sidebar navigation, command palette (Ctrl/Cmd+K),
 * Ctrl/Cmd+S save, pipeline click helper, clipboard buttons.
 */
(function () {
  "use strict";

  // Saved only when the user clicks the Theme button. (The old keys below were
  // written automatically from the OS setting on every load, so they're
  // ignored: the app opens in light mode unless dark was explicitly chosen.)
  var THEME_KEY = "cleome_theme_choice";
  var root = document.documentElement;

  /* ── Theme ─────────────────────────────────────────────────────────────── */
  function storedTheme() {
    try {
      localStorage.removeItem("cleome_theme");
      localStorage.removeItem("cleome_dark_mode");
      var t = localStorage.getItem(THEME_KEY);
      if (t === "dark" || t === "light") return t;
    } catch (e) { /* storage unavailable */ }
    return "light";
  }
  function applyTheme(t, remember) {
    root.setAttribute("data-bs-theme", t);
    root.setAttribute("data-theme", t);
    if (document.body) document.body.classList.toggle("pn-dark", t === "dark");
    if (remember) { try { localStorage.setItem(THEME_KEY, t); } catch (e) {} }
    var btn = document.getElementById("cl-theme-btn");
    if (btn) btn.setAttribute("aria-pressed", t === "dark" ? "true" : "false");
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("dark_mode_state", t === "dark");
  }
  applyTheme(storedTheme());   // before first paint: no flash
  document.addEventListener("DOMContentLoaded", function () {
    document.body.classList.toggle("pn-dark", root.getAttribute("data-bs-theme") === "dark");
  });

  /* ── Navigation ────────────────────────────────────────────────────────── */
  var Cleome = window.Cleome = window.Cleome || {};

  Cleome.go = function (value) {
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue("pn_navigate_to", value, { priority: "event" });
    }
    Cleome.markActive(value);
    Cleome.closeSidebar();
    var main = document.getElementById("cl-main");
    if (main) main.scrollTop = 0;
    window.scrollTo(0, 0);
  };

  Cleome.markActive = function (value) {
    document.querySelectorAll(".cl-nav-item").forEach(function (el) {
      var on = el.getAttribute("data-value") === value;
      el.classList.toggle("active", on);
      if (on) el.setAttribute("aria-current", "page"); else el.removeAttribute("aria-current");
    });
  };

  Cleome.toggleTheme = function () {
    applyTheme(root.getAttribute("data-bs-theme") === "dark" ? "light" : "dark", true);
  };

  Cleome.openSidebar  = function () { document.body.classList.add("cl-sidebar-open"); };
  Cleome.closeSidebar = function () { document.body.classList.remove("cl-sidebar-open"); };
  Cleome.toggleSidebar = function () { document.body.classList.toggle("cl-sidebar-open"); };
  Cleome.toggleCollapse = function () {
    var on = document.body.classList.toggle("cl-sidebar-collapsed");
    try { localStorage.setItem("cleome_sidebar_collapsed", on ? "1" : "0"); } catch (e) {}
  };
  document.addEventListener("DOMContentLoaded", function () {
    try {
      if (localStorage.getItem("cleome_sidebar_collapsed") === "1")
        document.body.classList.add("cl-sidebar-collapsed");
    } catch (e) {}
  });

  // Keep the sidebar highlight in sync when the server navigates (Go-there buttons etc.)
  $(document).on("shiny:sessioninitialized", function () {
    Shiny.addCustomMessageHandler("cl_active_page", function (v) { Cleome.markActive(v); });
    Shiny.setInputValue("dark_mode_state", root.getAttribute("data-bs-theme") === "dark");
  });

  /* ── Copy an element (table/text) to the clipboard, keeping its formatting ── */
  Cleome.copyEl = function (sel, btn) {
    var el = document.querySelector(sel);
    if (!el) return;
    var html = el.outerHTML, text = (el.innerText || "").trim();
    var tbl = el.querySelector("table");
    if (tbl) {
      text = Array.prototype.map.call(tbl.rows, function (r) {
        return Array.prototype.map.call(r.cells, function (c) { return c.innerText.trim(); }).join("\t");
      }).join("\n");
    }
    function done() {
      if (!btn) return;
      var old = btn.innerHTML;
      btn.classList.add("btn-success"); btn.classList.remove("btn-outline-primary");
      btn.innerHTML = "Copied";
      setTimeout(function () { btn.innerHTML = old; btn.classList.remove("btn-success"); btn.classList.add("btn-outline-primary"); }, 1500);
    }
    function fallback() {
      var range = document.createRange(); range.selectNodeContents(el);
      var s = window.getSelection(); s.removeAllRanges(); s.addRange(range);
      try { document.execCommand("copy"); done(); } catch (e) {}
      s.removeAllRanges();
    }
    if (navigator.clipboard && window.ClipboardItem) {
      navigator.clipboard.write([new ClipboardItem({
        "text/html": new Blob([html], { type: "text/html" }),
        "text/plain": new Blob([text], { type: "text/plain" })
      })]).then(done).catch(fallback);
    } else { fallback(); }
  };

  /* ── Command palette ───────────────────────────────────────────────────── */
  var palette, paletteInput, paletteList, paletteIdx = 0, paletteItems = [];

  function buildPalette() {
    palette = document.createElement("div");
    palette.id = "cl-palette";
    palette.className = "cl-palette";
    palette.setAttribute("role", "dialog");
    palette.setAttribute("aria-modal", "true");
    palette.setAttribute("aria-label", "Jump to a page");
    palette.hidden = true;
    palette.innerHTML =
      '<div class="cl-palette-box">' +
      '<input type="text" class="cl-palette-input" placeholder="Jump to a page…  (type to filter, ↑↓ to choose, Enter to go)" aria-label="Search pages" autocomplete="off">' +
      '<div class="cl-palette-list" role="listbox"></div>' +
      '<div class="cl-palette-foot"><kbd>Esc</kbd> close · <kbd>Ctrl</kbd>+<kbd>K</kbd> open anywhere · <kbd>Ctrl</kbd>+<kbd>S</kbd> save project</div>' +
      "</div>";
    document.body.appendChild(palette);
    paletteInput = palette.querySelector("input");
    paletteList  = palette.querySelector(".cl-palette-list");
    palette.addEventListener("mousedown", function (e) { if (e.target === palette) closePalette(); });
    paletteInput.addEventListener("input", renderPalette);
    paletteInput.addEventListener("keydown", function (e) {
      if (e.key === "ArrowDown") { paletteIdx = Math.min(paletteIdx + 1, paletteItems.length - 1); highlight(); e.preventDefault(); }
      else if (e.key === "ArrowUp") { paletteIdx = Math.max(paletteIdx - 1, 0); highlight(); e.preventDefault(); }
      else if (e.key === "Enter") { pick(paletteItems[paletteIdx]); e.preventDefault(); }
      else if (e.key === "Escape") { closePalette(); }
    });
  }
  function allPages() {
    var nav = (window.CLEOME_TIPS && CLEOME_TIPS.nav) || [];
    return [{ value: "home", label: "Home", group: "Start", desc: "Overview, examples and workflow progress" }].concat(nav);
  }
  function renderPalette() {
    var q = paletteInput.value.trim().toLowerCase();
    paletteItems = allPages().filter(function (p) {
      return !q || (p.label + " " + p.group + " " + p.desc).toLowerCase().indexOf(q) !== -1;
    });
    paletteIdx = 0;
    paletteList.innerHTML = "";
    if (!paletteItems.length) {
      paletteList.innerHTML = '<div class="cl-palette-empty">No matching page</div>';
      return;
    }
    paletteItems.forEach(function (p, i) {
      var row = document.createElement("div");
      row.className = "cl-palette-row";
      row.setAttribute("role", "option");
      row.innerHTML = '<span class="cl-palette-label"></span><span class="cl-palette-group"></span><span class="cl-palette-desc"></span>';
      row.children[0].textContent = p.label;
      row.children[1].textContent = p.group;
      row.children[2].textContent = p.desc;
      row.addEventListener("mousemove", function () { paletteIdx = i; highlight(); });
      row.addEventListener("click", function () { pick(p); });
      paletteList.appendChild(row);
    });
    highlight();
  }
  function highlight() {
    Array.prototype.forEach.call(paletteList.children, function (r, i) {
      r.classList.toggle("active", i === paletteIdx);
      if (i === paletteIdx && r.scrollIntoView) r.scrollIntoView({ block: "nearest" });
    });
  }
  function pick(p) { if (!p) return; closePalette(); Cleome.go(p.value); }
  function openPalette() {
    if (!palette) buildPalette();
    palette.hidden = false;
    paletteInput.value = "";
    renderPalette();
    paletteInput.focus();
  }
  function closePalette() { if (palette) palette.hidden = true; }
  Cleome.openPalette = openPalette;

  document.addEventListener("keydown", function (e) {
    var mod = e.ctrlKey || e.metaKey;
    if (mod && (e.key === "k" || e.key === "K")) { e.preventDefault(); openPalette(); }
    else if (mod && (e.key === "s" || e.key === "S")) {
      e.preventDefault();
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("quick_save", Math.random(), { priority: "event" });
    }
    else if (e.key === "Escape") { closePalette(); Cleome.closeSidebar(); }
  });

  /* ── Left/right arrow keys step through variables where a stepper is shown ── */
  document.addEventListener("keydown", function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey || e.shiftKey) return;
    if (e.key !== "ArrowLeft" && e.key !== "ArrowRight") return;
    var t = e.target;
    if (t && (/^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName) || t.isContentEditable)) return;
    var btns = document.querySelectorAll(e.key === "ArrowLeft" ? ".cl-var-prev" : ".cl-var-next");
    for (var i = 0; i < btns.length; i++) {
      if (btns[i].offsetParent !== null) { btns[i].click(); e.preventDefault(); break; }
    }
  });

  /* ── Pipeline helper: click a button once it exists and is visible ─────── */
  $(document).on("shiny:sessioninitialized", function () {
    Shiny.addCustomMessageHandler("cl_click_when_ready", function (msg) {
      var started = Date.now(), timeout = msg.timeout || 8000;
      (function poll() {
        var el = document.getElementById(msg.id);
        var visible = el && el.offsetParent !== null && !el.disabled;
        if (visible) {
          // let the module's inputs bind before the click reads them
          setTimeout(function () {
            el.click();
            Shiny.setInputValue("cl_click_ack", { token: msg.token, ok: true, t: Date.now() }, { priority: "event" });
          }, msg.settle || 700);
        } else if (Date.now() - started > timeout) {
          Shiny.setInputValue("cl_click_ack", { token: msg.token, ok: false, t: Date.now() }, { priority: "event" });
        } else {
          setTimeout(poll, 150);
        }
      })();
    });
  });

  /* ── Copy-to-clipboard buttons ─────────────────────────────────────────── */
  $(document).on("click", ".copy-btn[data-copy-source]", function () {
    var srcId = $(this).data("copy-source");
    var $src  = srcId ? $("#" + srcId) : null;
    var text  = "";
    if ($src && $src.length) text = $src.is("input,textarea") ? $src.val() : $src.text();
    text = $.trim(text);
    if (!text) return;
    var btn = this;
    function flash() {
      $(btn).addClass("btn-success text-white").removeClass("btn-outline-secondary");
      setTimeout(function () { $(btn).removeClass("btn-success text-white").addClass("btn-outline-secondary"); }, 1400);
    }
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(flash);
    } else {
      var ta = document.createElement("textarea");
      ta.value = text; ta.style.position = "fixed"; ta.style.opacity = "0";
      document.body.appendChild(ta); ta.select(); document.execCommand("copy");
      document.body.removeChild(ta); flash();
    }
  });
})();
