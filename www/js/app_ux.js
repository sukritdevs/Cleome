/* Cleome — app-level UX enhancements
 * Dark mode, Bootstrap tooltip init, clipboard feedback, progress strip
 */

(function () {
  "use strict";

  /* ── Dark mode ─────────────────────────────────────────────────────────────
   * Persists the dark/light preference to localStorage so the toggle survives
   * page refresh. Evidence: Shieh & Ko (2005) found dark-on-light reduces
   * eye strain for prolonged reading; dark themes preferred for data-heavy UIs
   * in low-light conditions (Google Material Design 3 dark mode guidelines).
   */
  var DARK_KEY = "cleome_dark_mode";

  function applyDarkClass(isDark) {
    if (isDark) {
      document.body.classList.add("pn-dark");
    } else {
      document.body.classList.remove("pn-dark");
    }
  }

  // Restore preference on page load.
  // NOTE: this script tag loads in <head> before <body> exists, so calling
  // applyDarkClass() here directly throws "Cannot read properties of null
  // (reading 'classList')" because document.body is still null. Deferring
  // to DOMContentLoaded guarantees body exists first.
  var savedDark = localStorage.getItem(DARK_KEY) === "1";
  document.addEventListener("DOMContentLoaded", function () {
    applyDarkClass(savedDark);
  });

  // Listen for Shiny input value sent from server via shinyjs
  $(document).on("shiny:sessioninitialized", function () {
    Shiny.addCustomMessageHandler("pn_set_dark_mode", function (isDark) {
      applyDarkClass(isDark);
      localStorage.setItem(DARK_KEY, isDark ? "1" : "0");
    });

    // Send stored preference back to Shiny on startup
    Shiny.setInputValue("dark_mode_stored", savedDark ? "1" : "0");
  });

  // ── Bootstrap Tooltips ────────────────────────────────────────────────────
  // Initialise all [data-bs-toggle="tooltip"] elements including dynamically
  // added ones (delegate via MutationObserver).
  function initTooltips(root) {
    var tips = root.querySelectorAll('[data-bs-toggle="tooltip"]');
    tips.forEach(function (el) {
      if (!el._bsTooltip) {
        el._bsTooltip = new bootstrap.Tooltip(el, { trigger: "hover focus" });
      }
    });
  }

  $(document).on("shiny:value shiny:recalculated", function () {
    initTooltips(document.body);
  });

  document.addEventListener("DOMContentLoaded", function () {
    initTooltips(document.body);
    // Re-init after any Shiny output updates
    var obs = new MutationObserver(function (mutations) {
      mutations.forEach(function (m) {
        m.addedNodes.forEach(function (n) {
          if (n.nodeType === 1) initTooltips(n);
        });
      });
    });
    obs.observe(document.body, { childList: true, subtree: true });
  });

  /* ── Copy-to-clipboard feedback (fallback for browsers without clipboard API)
   * Provides graceful degradation: uses navigator.clipboard when available,
   * falls back to execCommand for older browsers (Safari < 13.1).
   */
  $(document).on("click", ".copy-btn[data-copy-source]", function () {
    var srcId = $(this).data("copy-source");
    var $src  = srcId ? $("#" + srcId) : null;
    var text  = "";
    if ($src && $src.length) {
      text = $src.is("input,textarea") ? $src.val() : $src.text();
    }
    text = $.trim(text);
    if (!text) return;

    var btn = this;
    if (navigator.clipboard && navigator.clipboard.writeText) {
      navigator.clipboard.writeText(text).then(function () {
        $(btn).addClass("btn-success text-white").removeClass("btn-outline-secondary");
        setTimeout(function () {
          $(btn).removeClass("btn-success text-white").addClass("btn-outline-secondary");
        }, 1400);
      });
    } else {
      // execCommand fallback
      var ta = document.createElement("textarea");
      ta.value = text;
      ta.style.position = "fixed";
      ta.style.opacity  = "0";
      document.body.appendChild(ta);
      ta.select();
      document.execCommand("copy");
      document.body.removeChild(ta);
    }
  });

})();
