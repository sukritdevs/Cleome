/* Browser-version ("lite") additions for Cleome. Loaded only by the lite build.
 *  - a slim banner pointing to the full version
 *  - options that cannot work in the browser are crossed out and open a short dialog
 *  - tells the loading screen (parent page) when the app is ready
 */
(function () {
  "use strict";
  var FULL_URL = "__FULL_URL__";

  var FEATURES = {
    bggm: {
      name: "Bayesian GGM",
      why: "It needs a maths component that web browsers can't run yet."
    },
    hc: {
      name: "Hill-climbing DAG",
      why: "It relies on a package (bnlearn) that hasn't been rebuilt for web browsers yet. The PC algorithm still works here."
    },
    npn: {
      name: "Nonparanormal transformation",
      why: "It relies on a package (huge) that hasn't been rebuilt for web browsers yet."
    },
    ega: {
      name: "EGA pipeline",
      why: "It runs several heavy steps one after another (factor analysis, a bootstrapped network analysis and confirmatory modelling), which would be very slow on the single processor core a web browser gives it."
    }
  };

  // Whole pages that are not available. Every way of opening a page (sidebar, home cards,
  // "Jump to page") goes through Cleome.go, so that is where they are stopped.
  var LOCKED_PAGES = { psychometrics: "ega" };

  // Which elements to lock. Controls are rendered later by Shiny, so these are
  // re-checked whenever the page changes.
  var RULES = [
    { sel: 'input[type="radio"][value="bggm"]', key: "bggm" },
    { sel: 'input[type="radio"][name$="dag_method"][value="hc"]', key: "hc" },
    { sel: 'input[type="checkbox"][id$="dag_npn"]', key: "npn" },
    // drop-down lists (selectize) render their choices only when opened
    { sel: '.selectize-dropdown .option[data-value="hc"]', key: "hc", scope: 'select[id$="batch_dag_method"]' }
  ];

  function el(tag, attrs, children) {
    var e = document.createElement(tag);
    Object.keys(attrs || {}).forEach(function (k) {
      if (k === "text") e.textContent = attrs[k];
      else if (k === "class") e.className = attrs[k];
      else e.setAttribute(k, attrs[k]);
    });
    (children || []).forEach(function (c) { e.appendChild(c); });
    return e;
  }

  // ---- dialog -----------------------------------------------------------------
  var openDialog = null;
  function closeDialog() {
    if (!openDialog) return;
    document.removeEventListener("keydown", openDialog.onKey, true);
    openDialog.root.remove();
    if (openDialog.prev && openDialog.prev.focus) openDialog.prev.focus();
    openDialog = null;
  }
  function showDialog(title, bodyNodes) {
    closeDialog();
    var prev = document.activeElement;
    var cta = el("a", { class: "lite-cta", href: FULL_URL, target: "_blank", rel: "noopener", text: "Get the free full version" });
    var close = el("button", { type: "button", class: "lite-btn-quiet", text: "Close" });
    var card = el("div", { class: "lite-dialog", role: "dialog", "aria-modal": "true", "aria-label": title }, [
      el("h2", { text: title })
    ].concat(bodyNodes, [
      el("p", { class: "lite-small", text: "Free, no account needed. Download it, unzip it and double-click to start. The first start sets everything up (15 to 45 minutes, once); after that it opens in under a minute." }),
      el("div", { class: "lite-actions" }, [close, cta])
    ]));
    var root = el("div", { class: "lite-backdrop" }, [card]);
    function onKey(e) { if (e.key === "Escape") { e.stopPropagation(); closeDialog(); } }
    root.addEventListener("mousedown", function (e) { if (e.target === root) closeDialog(); });
    close.addEventListener("click", closeDialog);
    document.addEventListener("keydown", onKey, true);
    document.body.appendChild(root);
    openDialog = { root: root, onKey: onKey, prev: prev };
    cta.focus();
  }

  function showFeature(key) {
    var f = FEATURES[key];
    if (!f) return;
    showDialog(f.name + " isn't in the lite version", [el("p", { text: f.why })]);
  }

  function showOverview() {
    var list = el("ul", { class: "lite-list" }, Object.keys(FEATURES).map(function (k) {
      return el("li", { text: FEATURES[k].name });
    }));
    showDialog("What's different in the lite version?", [
      el("p", { text: "Cleome normally runs on your own computer. Here it runs inside your browser, which can't run every statistics package yet and gives it only one processor core. So a few features are missing, and long jobs like bootstrapping are slower." }),
      el("p", { class: "lite-label", text: "Not available here (shown crossed out):" }),
      list,
      el("p", { class: "lite-label", text: "Slower here:" }),
      el("ul", { class: "lite-list" }, [el("li", { text: "Bootstrapping (edge accuracy, stability, DAG bootstrap)" })])
    ]);
  }

  // ---- locking ------------------------------------------------------------------
  function mark(node, key) {
    if (node.getAttribute("data-lite-locked")) return;
    node.setAttribute("data-lite-locked", key);
    node.setAttribute("aria-disabled", "true");
    var label = node.closest("label");
    var textNode = label ? (label.querySelector("span") || label) : node;
    textNode.classList.add("lite-strike");
    (label || node).classList.add("lite-locked");
    (label || node).appendChild(el("span", { class: "lite-badge", text: "Full version only" }));
    if (node.type === "radio" || node.type === "checkbox") node.checked = false;
  }

  function scan() {
    RULES.forEach(function (r) {
      document.querySelectorAll(r.sel).forEach(function (node) {
        if (r.scope) {
          var box = node.closest(".shiny-input-container");
          if (!box || !box.querySelector(r.scope)) return;
        }
        mark(node, r.key);
      });
    });
  }

  function lockedFrom(t) {
    if (!t || !t.closest) return null;
    var hit = t.closest("[data-lite-locked]");
    if (hit) return hit;
    var label = t.closest("label");
    return label ? label.querySelector("[data-lite-locked]") : null;
  }

  function block(e) {
    var hit = lockedFrom(e.target);
    if (!hit) return;
    e.preventDefault();
    e.stopPropagation();
    if (e.type === "click") showFeature(hit.getAttribute("data-lite-locked"));
  }

  // ---- banner -------------------------------------------------------------------
  function addBanner() {
    if (document.getElementById("lite-bar")) return true;
    var host = document.querySelector(".cl-content");
    if (!host) return false;
    var more = el("button", { type: "button", class: "lite-link", text: "What's different?" });
    more.addEventListener("click", showOverview);
    var bar = el("div", { id: "lite-bar", role: "region", "aria-label": "About the lite version" }, [
      el("span", { class: "lite-pill", text: "LITE" }),
      el("span", { class: "lite-msg", text: "Browser version of Cleome. Your data never leaves this computer." }),
      more,
      el("span", { class: "lite-spacer" }),
      el("a", { class: "lite-cta", href: FULL_URL, target: "_blank", rel: "noopener", text: "Get the free full version" })
    ]);
    host.insertBefore(bar, host.firstChild);
    return true;
  }

  // Cross out the buttons that lead to an unavailable page, and stop them opening it.
  function guardPages() {
    if (window.Cleome && typeof Cleome.go === "function" && !Cleome.go.liteGuarded) {
      var open = Cleome.go;
      Cleome.go = function (value) {
        if (LOCKED_PAGES[value]) { showFeature(LOCKED_PAGES[value]); return; }
        return open.apply(this, arguments);
      };
      Cleome.go.liteGuarded = true;
    }
    Object.keys(LOCKED_PAGES).forEach(function (page) {
      var sels = [['.cl-nav-item[data-value="' + page + '"]', ".cl-nav-label"],
                  ['.cl-card-link[onclick*="\'' + page + '\'"]', ".cl-card-title"]];
      sels.forEach(function (s) {
        document.querySelectorAll(s[0]).forEach(function (btn) {
          if (btn.getAttribute("data-lite-locked")) return;
          btn.setAttribute("data-lite-locked", LOCKED_PAGES[page]);
          btn.classList.add("lite-locked", "lite-locked-page");
          var label = btn.querySelector(s[1]);
          if (label) {
            label.classList.add("lite-strike");
            // the tag goes after the label, not inside it, so it is not dimmed and crossed out with it
            label.insertAdjacentElement("afterend", el("span", { class: "lite-badge lite-badge-page", text: "Full version only" }));
          }
        });
      });
    });
  }

  // A "LITE" tag next to the logo and name in the sidebar.
  function tagBrand() {
    var name = document.querySelector(".cl-brand-name");
    if (!name || name.querySelector(".lite-pill-nav")) return;
    name.appendChild(el("span", { class: "lite-pill lite-pill-nav", text: "LITE" }));
  }

  // ---- start up -----------------------------------------------------------------
  var told = false;
  function tick() {
    tagBrand();
    guardPages();
    var haveBar = addBanner();
    scan();
    if (!told && haveBar && document.querySelector("#sidebar_nav *")) {
      told = true;
      try { window.parent.postMessage({ type: "cleome-ready" }, "*"); } catch (e) { /* not framed */ }
    }
  }

  document.addEventListener("click", block, true);
  document.addEventListener("mousedown", block, true);
  var queued = false;
  new MutationObserver(function () {
    if (queued) return;
    queued = true;
    requestAnimationFrame(function () { queued = false; tick(); });
  }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener("DOMContentLoaded", tick);
  tick();
})();
