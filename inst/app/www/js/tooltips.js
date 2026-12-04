/* Cleome — universal tooltip + citation engine
 *
 * 1. Every Shiny input label gets a small ⓘ icon; every button, download link,
 *    inner tab and sidebar entry gets a hover/focus tooltip. Text comes from
 *    R/helpers/tooltips.R (injected as window.CLEOME_TIPS by app.R).
 * 2. Controls whose claim has sources (TOOLTIP_REFS) get a clickable ⓘ that opens a
 *    popover with the explanation AND hyperlinked citations.
 * 3. Any "Author (Year)" text that matches the citation registry is turned into a
 *    hyperlink to its DOI, everywhere on the page (including dynamic outputs).
 *
 * Lookup order for a control with full id "est-gamma":
 *   1. exact["est::gamma"]   2. exact["gamma"]   3. first matching pattern
 *
 * Dev helper: run cleomeMissingTips() in the browser console to list controls
 * that still have no tooltip.
 */
(function () {
  "use strict";

  var INFO_SVG =
    '<svg xmlns="http://www.w3.org/2000/svg" width="14" height="14" viewBox="0 0 16 16" fill="currentColor" aria-hidden="true">' +
    '<path d="M8 15A7 7 0 1 1 8 1a7 7 0 0 1 0 14m0 1A8 8 0 1 0 8 0a8 8 0 0 0 0 16"/>' +
    '<path d="m8.93 6.588-2.29.287-.082.38.45.083c.294.07.352.176.288.469l-.738 3.468c-.194.897.105 1.319.808 1.319.545 0 1.178-.252 1.465-.598l.088-.416c-.2.176-.492.246-.686.246-.275 0-.375-.193-.304-.533zM9 4.5a1 1 0 1 1-2 0 1 1 0 0 1 2 0"/></svg>';

  function tips() { return window.CLEOME_TIPS || { exact: {}, patterns: [], nav: [], refs: {}, citations: [] }; }

  function keysFor(fullId) {
    var dash = fullId.indexOf("-");
    var mod = dash > 0 ? fullId.slice(0, dash) : "";
    var local = dash > 0 ? fullId.slice(dash + 1) : fullId;
    var last = local.split("-").pop();
    return { keys: [mod + "::" + local, local, last], local: local, last: last };
  }

  function lookup(fullId) {
    if (!fullId) return null;
    var T = tips(), k = keysFor(fullId);
    for (var i = 0; i < k.keys.length; i++) if (T.exact[k.keys[i]]) return T.exact[k.keys[i]];
    for (var j = 0; j < T.patterns.length; j++) {
      try {
        var re = new RegExp(T.patterns[j].re);
        if (re.test(k.local) || re.test(k.last)) return T.patterns[j].text;
      } catch (e) { /* ignore bad pattern */ }
    }
    return null;
  }

  function lookupRefs(fullId) {
    if (!fullId) return null;
    var T = tips(), k = keysFor(fullId), R = T.refs || {};
    for (var i = 0; i < k.keys.length; i++) if (R[k.keys[i]]) return R[k.keys[i]];
    return null;
  }

  function esc(s) { var d = document.createElement("div"); d.textContent = s; return d.innerHTML; }

  function makeTooltip(el, text, placement) {
    if (!window.bootstrap || !bootstrap.Tooltip) return;
    el.setAttribute("data-bs-toggle", "tooltip");
    el.setAttribute("data-bs-title", text);
    el.setAttribute("data-bs-placement", placement || "top");
    el.removeAttribute("title");
    if (!bootstrap.Tooltip.getInstance(el)) {
      new bootstrap.Tooltip(el, {
        container: "body", trigger: "hover focus", delay: { show: 250, hide: 50 },
        customClass: "cl-tooltip"
      });
    }
  }

  // Popover with text + hyperlinked sources; toggled by click, closed by outside click.
  function makePopover(el, text, refs) {
    if (!window.bootstrap || !bootstrap.Popover) return makeTooltip(el, text, "top");
    var html = "<div>" + esc(text) + "</div>";
    if (refs && refs.length) {
      html += '<div class="mt-2 fw-semibold small">Sources</div><ul class="cl-pop-refs">' +
        refs.map(function (r) {
          return '<li><a href="' + esc(r[1]) + '" target="_blank" rel="noopener">' + esc(r[0]) + "</a></li>";
        }).join("") + "</ul>";
    }
    el.classList.add("has-refs");
    if (!bootstrap.Popover.getInstance(el)) {
      new bootstrap.Popover(el, {
        container: "body", html: true, sanitize: false, trigger: "click", placement: "top",
        content: html, customClass: "cl-pop"
      });
    }
  }

  function iconFor(text, refs) {
    var s = document.createElement("span");
    s.className = "cl-tip";
    s.tabIndex = 0;
    s.setAttribute("role", "button");
    s.setAttribute("aria-label", "Help: " + text);
    s.innerHTML = INFO_SVG;
    if (refs && refs.length) {
      s.setAttribute("aria-label", "Help and sources: " + text);
      makePopover(s, text, refs);
    } else {
      makeTooltip(s, text, "top");
    }
    return s;
  }

  function controlId(container) {
    if (container.id && /shiny-input-(radiogroup|checkboxgroup)/.test(container.className)) return container.id;
    var el = container.querySelector(
      "input[id],select[id],textarea[id],.shiny-input-radiogroup[id],.shiny-input-checkboxgroup[id],.js-range-slider[id]"
    );
    return el ? el.id : (container.id || null);
  }

  function decorate(root) {
    root = root || document.body;
    if (!root.querySelectorAll) return;

    // 1. Input containers → ⓘ in the label (or tooltip on the whole container)
    root.querySelectorAll(".shiny-input-container").forEach(function (c) {
      if (c.dataset.clTip) return;
      var id = controlId(c);
      if (!id) return;
      var text = lookup(id);
      if (!text) return;
      var refs = lookupRefs(id);
      var label = c.querySelector(":scope > label.control-label, :scope > .control-label, :scope > label, :scope .form-check-label, label.control-label");
      c.dataset.clTip = "1";
      if (label && label.querySelector(".pn-tip")) return;   // legacy tip_icon() already present
      if (label && !label.querySelector(".cl-tip")) {
        label.appendChild(iconFor(text, refs));
      } else if (!label || label.textContent.trim() === "") {
        if (refs && refs.length) { var ic = iconFor(text, refs); c.insertBefore(ic, c.firstChild); }
        else makeTooltip(c, text, "top");
      }
    });

    // 2. Buttons and download links (hover tooltip; sources get their own ⓘ after the button)
    root.querySelectorAll(".action-button[id], a.shiny-download-link[id], button.shiny-download-link[id]").forEach(function (b) {
      if (b.dataset.clTip) return;
      var text = lookup(b.id);
      if (!text) return;
      b.dataset.clTip = "1";
      makeTooltip(b, text, "top");
      var refs = lookupRefs(b.id);
      if (refs && refs.length && b.parentNode) {
        var ic = iconFor(text, refs);
        ic.classList.add("ms-1");
        b.parentNode.insertBefore(ic, b.nextSibling);
      }
    });

    // 3. Inner tabs (navset_card_tab etc.) — described by tab text
    root.querySelectorAll(".card-header .nav-link, .nav-tabs .nav-link, .nav-pills .nav-link").forEach(function (a) {
      if (a.dataset.clTip) return;
      var t = (a.textContent || "").trim();
      var text = (tips().tabs || {})[t];
      if (!text) return;
      a.dataset.clTip = "1";
      makeTooltip(a, text, "bottom");
    });

    // 3b. Legacy tip_icon() helper (R/helpers/ux_helpers.R) — same engine, same look
    root.querySelectorAll(".pn-tip").forEach(function (el) {
      if (el.dataset.clTip) return;
      var text = el.getAttribute("title") || el.getAttribute("data-bs-title");
      if (!text) return;
      el.dataset.clTip = "1";
      el.classList.add("cl-tip");
      makeTooltip(el, text, "right");
    });

    // 4. Anything explicitly annotated by the server: data-cl-tip-text
    root.querySelectorAll("[data-cl-tip-text]").forEach(function (el) {
      if (el.dataset.clTip) return;
      el.dataset.clTip = "1";
      makeTooltip(el, el.getAttribute("data-cl-tip-text"), el.getAttribute("data-cl-tip-placement") || "top");
    });

    linkCitations(root);
  }

  /* ── Automatic citation hyperlinks ─────────────────────────────────────── */
  var citeRes = null;
  function compiled() {
    if (citeRes) return citeRes;
    citeRes = [];
    (tips().citations || []).forEach(function (c) {
      try { citeRes.push({ re: new RegExp(c.re), url: c.url }); } catch (e) { /* skip bad pattern */ }
    });
    return citeRes;
  }
  var SKIP = { A: 1, SCRIPT: 1, STYLE: 1, TEXTAREA: 1, INPUT: 1, SELECT: 1, OPTION: 1, PRE: 1, CODE: 1,
               BUTTON: 1, LABEL: 1, SVG: 1, TITLE: 1 };
  function skipNode(n) {
    for (var p = n.parentNode; p && p !== document.body; p = p.parentNode) {
      if (p.nodeType === 1 && (SKIP[p.tagName] || (p.classList && (p.classList.contains("cl-sidebar") ||
          p.classList.contains("dataTables_wrapper") || p.classList.contains("no-cite") ||
          p.classList.contains("tooltip") || p.classList.contains("popover") ||
          p.classList.contains("cl-palette") || p.classList.contains("selectize-control")))))
        return true;
    }
    return false;
  }
  var YEAR = /(?:19|20)\d\d/;
  function linkCitations(root) {
    var res = compiled();
    if (!res.length || !root || !document.createTreeWalker) return;
    var walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null);
    var nodes = [], n;
    while ((n = walker.nextNode())) {
      if (n.nodeValue.length > 6 && YEAR.test(n.nodeValue) && !skipNode(n)) nodes.push(n);
    }
    nodes.forEach(function (node) {
      var text = node.nodeValue, spans = [];
      res.forEach(function (c) {
        var g = new RegExp(c.re.source, "g"), m;
        while ((m = g.exec(text))) {
          var s = m.index, e = s + m[0].length;
          if (!spans.some(function (x) { return s < x.e && e > x.s; })) spans.push({ s: s, e: e, url: c.url });
          if (m[0].length === 0) g.lastIndex++;
        }
      });
      if (!spans.length) return;
      spans.sort(function (a, b) { return a.s - b.s; });
      var frag = document.createDocumentFragment(), pos = 0;
      spans.forEach(function (x) {
        if (x.s > pos) frag.appendChild(document.createTextNode(text.slice(pos, x.s)));
        var a = document.createElement("a");
        a.href = x.url; a.target = "_blank"; a.rel = "noopener"; a.className = "cl-cite";
        a.textContent = text.slice(x.s, x.e);
        frag.appendChild(a);
        pos = x.e;
      });
      if (pos < text.length) frag.appendChild(document.createTextNode(text.slice(pos)));
      if (node.parentNode) node.parentNode.replaceChild(frag, node);
    });
  }

  // Batch DOM mutations into one pass per animation frame.
  var pending = false;
  function schedule() {
    if (pending) return;
    pending = true;
    requestAnimationFrame(function () { pending = false; decorate(document.body); });
  }

  document.addEventListener("DOMContentLoaded", function () {
    decorate(document.body);
    new MutationObserver(schedule).observe(document.body, { childList: true, subtree: true });
  });
  if (window.jQuery) {
    jQuery(document).on("shiny:value shiny:recalculated shiny:idle", schedule);
  }

  // Close hover tooltips on click; close citation popovers on any outside click.
  document.addEventListener("click", function (ev) {
    document.querySelectorAll(".cl-tooltip").forEach(function (t) { t.remove(); });
    if (!(ev.target.closest && (ev.target.closest(".popover") || ev.target.closest(".cl-tip.has-refs")))) {
      document.querySelectorAll(".cl-tip.has-refs").forEach(function (el) {
        var inst = window.bootstrap && bootstrap.Popover.getInstance(el);
        if (inst) inst.hide();
      });
    }
  }, true);

  window.cleomeMissingTips = function () {
    var out = [];
    document.querySelectorAll(".shiny-input-container").forEach(function (c) {
      var id = controlId(c);
      if (id && !c.dataset.clTip && !/^selectize|-selectized$/.test(id)) out.push({ kind: "input", id: id });
    });
    document.querySelectorAll(".action-button[id], a.shiny-download-link[id]").forEach(function (b) {
      if (!b.dataset.clTip) out.push({ kind: "button", id: b.id });
    });
    return out;
  };
  window.cleomeDecorate = decorate;
  window.cleomeLinkCitations = linkCitations;
})();
