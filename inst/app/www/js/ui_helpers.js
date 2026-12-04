/* ── Var-Checklist widget (vcl) ────────────────────────────────────────────── *
 *
 * Items: .vcl-item[data-val][data-gid?]  — one div per variable, NO native checkbox
 * Groups: .vcl-group-header[data-for-gid] — sticky header with master checkbox
 * Count:  #<id>-count
 *
 * Visual state is driven ENTIRELY by inline styles set by vclSetItem().
 * Never rely on CSS class selectors for visual state — Bootstrap specificity
 * can override them. Inline styles always win.
 *
 * Public API:
 *   vclSetItem(el, on)            — set one item's visual + class state
 *   vclSetItemByVal(id, val, on)  — set by data-val (used from R via shinyjs)
 *   vclSync(id)                   — push selection to Shiny immediately
 *   vclSyncLater(id)              — debounced vclSync (350 ms)
 *   vclAll(id) / vclNone(id)      — bulk select / deselect
 *   vclGroupToggle(id, gid, on)   — toggle entire group
 *   vclUpdateCount(id)            — refresh "X / Y" badge
 */

/* ── Visual state: inline styles so Bootstrap can't override ─────────────── */

var VCL_ON = {
  background  : '#f0fdf4',          /* light green tint */
  color       : '#166534',          /* dark green text */
  borderLeft  : '3px solid #22c55e',
  fontWeight  : '500',
  borderBottom: '1px solid #dcfce7',
  paddingLeft : '9px'
};
var VCL_OFF = {
  background  : '#ffffff',
  color       : '#64748b',          /* slate-500 — clearly muted */
  borderLeft  : '3px solid transparent',
  fontWeight  : '400',
  borderBottom: '1px solid #f1f5f9',
  paddingLeft : '9px'
};
var VCL_HOVER_ON  = '#dcfce7';
var VCL_HOVER_OFF = '#f8fafc';

function vclApplyStyle(el, styles) {
  for (var k in styles) {
    if (Object.prototype.hasOwnProperty.call(styles, k)) el.style[k] = styles[k];
  }
}

function vclSetItem(el, on) {
  /* 1. toggle the CSS class (needed by vclSync querySelector) */
  el.classList.toggle('vcl-selected', on);
  /* 2. set inline styles — overrides all Bootstrap rules */
  vclApplyStyle(el, on ? VCL_ON : VCL_OFF);
  /* 3. update the checkmark icon span */
  var icon = el.querySelector('.vcl-icon');
  if (icon) {
    icon.textContent     = on ? '✓' : '';
    icon.style.color     = on ? '#22c55e' : '';
    icon.style.fontWeight= on ? '900'    : '';
  }
}

function vclSetItemByVal(listId, val, on) {
  /* Used from R via shinyjs::runjs — set a specific item by data-val */
  var items = document.querySelectorAll('#' + listId + ' .vcl-item');
  for (var i = 0; i < items.length; i++) {
    if (items[i].getAttribute('data-val') === val) {
      vclSetItem(items[i], on);
      return;
    }
  }
}

/* ── Hover effects (JS-driven so inline styles are respected) ─────────────── */
$(document).on('mouseenter', '.vcl-item', function () {
  this.style.background = $(this).hasClass('vcl-selected') ? VCL_HOVER_ON : VCL_HOVER_OFF;
});
$(document).on('mouseleave', '.vcl-item', function () {
  this.style.background = $(this).hasClass('vcl-selected') ? VCL_ON.background : VCL_OFF.background;
});

/* ── Core sync ───────────────────────────────────────────────────────────── */

function vclSync(id) {
  if (typeof Shiny === 'undefined') return;
  var vals = [];
  document.querySelectorAll('#' + id + ' .vcl-item.vcl-selected').forEach(function (el) {
    vals.push(el.getAttribute('data-val'));
  });
  Shiny.setInputValue(id, vals.length ? vals : null, { priority: 'deferred' });
}

var _vclSyncTimers = {};
function vclSyncLater(id) {
  clearTimeout(_vclSyncTimers[id]);
  _vclSyncTimers[id] = setTimeout(function () { vclSync(id); }, 350);
}

/* ── UI helpers ──────────────────────────────────────────────────────────── */

function vclUpdateCount(id) {
  var total = document.querySelectorAll('#' + id + ' .vcl-item').length;
  var sel   = document.querySelectorAll('#' + id + ' .vcl-item.vcl-selected').length;
  var badge = document.getElementById(id + '-count');
  if (badge) badge.textContent = sel + ' / ' + total;
}

function vclUpdateGroupHeader(listId, gid) {
  var $body  = $('#' + listId);
  var $items = $body.find('.vcl-item[data-gid="' + gid + '"]');
  if (!$items.length) return;
  var total = $items.length;
  var sel   = $items.filter('.vcl-selected').length;
  var $hdr  = $body.closest('.vcl-wrap').find('.vcl-group-header[data-for-gid="' + gid + '"]');
  var cb    = $hdr.find('input[type="checkbox"]')[0];
  if (!cb) return;
  cb.checked       = sel > 0;
  cb.indeterminate = sel > 0 && sel < total;
}

function vclUpdateAllGroupHeaders(listId) {
  $('#' + listId).closest('.vcl-wrap').find('.vcl-group-header[data-for-gid]').each(function () {
    var gid = $(this).attr('data-for-gid');
    if (gid) vclUpdateGroupHeader(listId, gid);
  });
}

/* ── Bulk operations ─────────────────────────────────────────────────────── */

function vclAll(id) {
  document.querySelectorAll('#' + id + ' .vcl-item').forEach(function (el) { vclSetItem(el, true); });
  vclUpdateAllGroupHeaders(id);
  vclUpdateCount(id);
  vclSync(id);
}

function vclNone(id) {
  document.querySelectorAll('#' + id + ' .vcl-item').forEach(function (el) { vclSetItem(el, false); });
  vclUpdateAllGroupHeaders(id);
  vclUpdateCount(id);
  vclSync(id);
}

function vclGroupToggle(listId, gid, on) {
  document.querySelectorAll('#' + listId + ' .vcl-item[data-gid="' + gid + '"]').forEach(function (el) {
    vclSetItem(el, on);
  });
  vclUpdateGroupHeader(listId, gid);
  vclUpdateCount(listId);
  vclSync(listId);
}

/* ── Click + shift-click handler ─────────────────────────────────────────── */
(function () {
  var _lastIdx = {};

  $(document).on('click', '.vcl-item', function (e) {
    e.preventDefault();
    var $list  = $(this).closest('.vcl-body');
    var id     = $list.attr('id');
    var $items = $list.find('.vcl-item:visible');
    var idx    = $items.index(this);
    var gid    = $(this).attr('data-gid');

    if (e.shiftKey && _lastIdx[id] !== undefined && idx >= 0) {
      var from = Math.min(_lastIdx[id].idx, idx);
      var to   = Math.max(_lastIdx[id].idx, idx);
      var on   = _lastIdx[id].on;
      $items.slice(from, to + 1).each(function () { vclSetItem(this, on); });
      _lastIdx[id] = { idx: idx, on: on };
    } else {
      var nowOn = !$(this).hasClass('vcl-selected');
      vclSetItem(this, nowOn);
      if (idx >= 0) _lastIdx[id] = { idx: idx, on: nowOn };
    }

    if (gid) vclUpdateGroupHeader(id, gid);
    else     vclUpdateAllGroupHeaders(id);
    vclUpdateCount(id);
    vclSyncLater(id);
  });

  /* ── Search filter ───────────────────────────────────────────────────────── */
  $(document).on('input', '.vcl-search', function () {
    var q      = this.value.toLowerCase().trim();
    var listId = $(this).data('target');
    var $body  = $('#' + listId);

    $body.find('.vcl-item').each(function () {
      var match = !q || ($(this).attr('data-val') || '').toLowerCase().indexOf(q) >= 0;
      $(this).toggle(match);
    });

    $body.closest('.vcl-wrap').find('.vcl-group-header[data-for-gid]').each(function () {
      var gid     = $(this).attr('data-for-gid');
      var visible = $body.find('.vcl-item[data-gid="' + gid + '"]:visible').length;
      $(this).toggle(!q || visible > 0);
    });
  });
})();

/* ── Scroll-position lock ─────────────────────────────────────────────────── *
 *
 * On mousedown inside the VCL or var-table, capture the current scroll Y.
 * On every shiny:value / shiny:recalculated event, restore it.
 * Release the lock 200 ms after the last such event so cascading renders
 * (e.g. DT data refresh) don't re-jump the page.
 */
(function () {
  var savedY       = -1;
  var releaseTimer = null;

  function restoreScroll() {
    if (savedY >= 0) window.scrollTo({ top: savedY, behavior: 'instant' });
  }

  function scheduleRelease() {
    clearTimeout(releaseTimer);
    releaseTimer = setTimeout(function () { savedY = -1; }, 200);
  }

  $(document).on('mousedown',
    '.vcl-item, .vcl-group-header, .var-table .bootstrap-switch, .var-table select',
    function () {
      savedY = window.scrollY || window.pageYOffset || 0;
      clearTimeout(releaseTimer);
    }
  );

  $(document).on('shiny:value shiny:recalculated', function () {
    restoreScroll();
    scheduleRelease();
  });
})();
