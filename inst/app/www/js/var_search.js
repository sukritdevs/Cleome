/* Variable search filter for the Variable Setup card.
 * Targets any input inside a .pn-var-search-wrap div and filters
 * sibling .var-row elements within the same .card-body.
 */
$(document).on('input', '.pn-var-search-wrap input', function () {
  var q    = $(this).val().toLowerCase();
  var $body = $(this).closest('.card-body');
  $body.find('.var-row').each(function () {
    var nm = $(this).attr('data-varname') || '';
    $(this).toggle(!q || nm.indexOf(q) !== -1);
  });
});
