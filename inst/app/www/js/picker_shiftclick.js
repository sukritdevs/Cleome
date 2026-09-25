/* Shift+click range selection for shinyWidgets pickerInput (bootstrap-select).
 * Loaded globally once — covers every picker on the page.
 *
 * Normal click  → bootstrap-select handles it; we record the option index + new state.
 * Shift+click   → we intercept on mousedown (before the browser generates a click)
 *                 via e.preventDefault(), then manually select/deselect the range.
 */
(function () {
  if (window._pnShiftSelect) return;
  window._pnShiftSelect = true;

  var lastState = {}; // { [selectId]: { idx: number, isSelected: bool } }

  function pid($picker) {
    return $picker.find('select').attr('id') || '';
  }

  function optIdx($li, $select) {
    var txt = $li.find('a span.text').text().trim();
    var idx = -1;
    $select.find('option').each(function (i) {
      if ($(this).text().trim() === txt) { idx = i; return false; }
    });
    return idx;
  }

  // After a normal click bootstrap-select has already toggled the li's 'selected'
  // class, so hasClass('selected') reflects the NEW state.
  $(document).on(
    'click',
    '.bootstrap-select .dropdown-menu.inner > li:not(.disabled)',
    function (e) {
      if (e.shiftKey) return; // handled on mousedown
      var $p  = $(this).closest('.bootstrap-select');
      var $s  = $p.find('select');
      var id  = pid($p);
      if (!id) return;
      lastState[id] = { idx: optIdx($(this), $s), isSelected: $(this).hasClass('selected') };
    }
  );

  // Intercept shift+click on mousedown so e.preventDefault() cancels the
  // subsequent click event before bootstrap-select's handler can run.
  $(document).on(
    'mousedown',
    '.bootstrap-select .dropdown-menu.inner > li:not(.disabled)',
    function (e) {
      if (!e.shiftKey) return;
      var $p  = $(this).closest('.bootstrap-select');
      var $s  = $p.find('select');
      var id  = pid($p);
      if (!id || !lastState[id]) return;

      e.preventDefault();
      e.stopPropagation();

      var cur  = optIdx($(this), $s);
      var last = lastState[id].idx;
      var on   = lastState[id].isSelected;
      if (cur < 0 || last < 0) return;

      var from = Math.min(last, cur);
      var to   = Math.max(last, cur);
      var vals = [].concat($s.val() || []);

      $s.find('option').slice(from, to + 1).each(function () {
        var v   = $(this).val();
        var has = vals.indexOf(v) >= 0;
        if (on  && !has) vals.push(v);
        if (!on && has)  vals = vals.filter(function (x) { return x !== v; });
      });

      $s.selectpicker('val', vals);
      $s.trigger('change');

      lastState[id] = { idx: cur, isSelected: on };
    }
  );
})();
