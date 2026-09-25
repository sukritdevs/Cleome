/* Shift+click range selection for shinyWidgets switchInput (bootstrap-switch)
 * inside the Variable Setup table (.var-table).
 * Loaded globally once via app.R header — no per-module inline script needed.
 */
(function () {
  if (window._pnSwitchShiftBound) return;
  window._pnSwitchShiftBound = true;

  var lastIdx = -1;
  var lastVal = null;

  $(document).on('click', '.var-table .bootstrap-switch', function (e) {
    var $rows  = $('.var-table .var-row:visible');
    var $row   = $(this).closest('.var-row');
    var curIdx = $rows.index($row);
    var nowOn  = $(this).hasClass('bootstrap-switch-on');

    if (e.shiftKey && lastIdx >= 0 && curIdx >= 0 && curIdx !== lastIdx) {
      var from = Math.min(lastIdx, curIdx);
      var to   = Math.max(lastIdx, curIdx);
      $rows.slice(from, to + 1).each(function () {
        var $sw  = $(this).find('.bootstrap-switch');
        var isOn = $sw.hasClass('bootstrap-switch-on');
        if (isOn !== lastVal) {
          $sw.find('input[type=checkbox]').bootstrapSwitch('state', lastVal, false);
        }
      });
    } else {
      lastVal = nowOn;
    }
    lastIdx = curIdx;
  });
})();
