# Styles and scripts of the page.

.nmx_views <- c("runs", "run", "edit", "analyses", "jobs", "covariates",
                "compare", "tree", "vpc", "data")

# Layout of a DT table: only the table scrolls sideways. (With scrollX, DT
# draws the header twice, which shows on a phone.)
.nmx_dom <- function(x) sub("t", "<\"nmx-scroll\"t>", x, fixed = TRUE)

.nmx_css <- "
#ctl_text, pre.shiny-text-output { font-family: Consolas, Menlo, monospace;
  font-size: 0.85rem; }
#ctl_text { white-space: pre; overflow-x: auto; }
pre.shiny-text-output { max-height: 480px; overflow: auto; }
.nmx-scroll { overflow-x: auto; }
.nmx-scroll th { white-space: nowrap; }
#nmx_lost { position: fixed; left: 0; right: 0; bottom: 0; z-index: 100000;
  padding: 1rem 1rem calc(1rem + env(safe-area-inset-bottom)); background: #fff3cd;
  color: #664d03; border-top: 1px solid #ffe69c; }
#nmx_lost button { margin-top: .5rem; }
@media (max-width: 575.98px) {
  .nmx-wide { display: none !important; }
  .nmx-scroll table.dataTable { font-size: 0.85rem; }
  pre.shiny-text-output { font-size: 0.72rem; }
  /* below 16 px, Safari zooms in when the field is touched */
  #ctl_text { font-size: 16px; }
}"

.nmx_js <- "
$(function() {
  var closed = false, unsaved = false, lost = false, timer = null;

  // last page, once the application is stopped (a browser lets a page close
  // its tab only in some cases)
  Shiny.addCustomMessageHandler('nmx_quit', function(text) {
    closed = true;
    $(document.body).empty().append(
      $('<style>').text('#shiny-disconnected-overlay { display: none; }'),
      $('<p id=\"nmx_closed\" class=\"p-5 fs-5\">').text(text));
    window.close();
  });
  Shiny.addCustomMessageHandler('nmx_unsaved', function(x) { unsaved = x; });

  // ---- connection lost ----
  function reload() {
    try {
      sessionStorage.setItem('nmx_restore', JSON.stringify({
        dir: $('#dir').val(), run: $('#run').val(), ctl_run: $('#ctl_run').val(),
        view: Shiny.shinyapp.$inputValues.view }));
    } catch (e) {}
    window.location.reload();
  }
  function bar(text, button) {
    $('#nmx_lost').remove();
    var b = $('<div id=\"nmx_lost\" role=\"alert\">').append($('<div>').text(text));
    if (button) b.append($('<button type=\"button\" class=\"btn btn-warning\">')
      .text(button).on('click', reload));
    $(document.body).append(b);
  }
  function retry() {
    clearTimeout(timer);
    if (!lost || closed || document.hidden) return;
    var stop = new AbortController();
    var t = setTimeout(function() { stop.abort(); }, 5000);
    fetch(window.location.href, { cache: 'no-store', signal: stop.signal })
      .then(function(r) {
        clearTimeout(t);
        if (!r.ok) throw new Error(r.status);
        if (unsaved) {
          bar('The connection was lost and the text of the Edit view is not saved. ' +
              'Copy it if you need it, then reload.', 'Reload and lose the text');
        } else reload();
      })
      .catch(function() {
        clearTimeout(t);
        bar('Connection lost: the computer does not answer. Trying again...');
        timer = setTimeout(retry, 3000);
      });
  }
  $(document).on('shiny:disconnected', function() {
    if (closed) return;
    lost = true;
    timer = setTimeout(retry, 300);
  });
  document.addEventListener('visibilitychange', retry);
  window.addEventListener('pageshow', retry);
  $(document).one('shiny:idle', function() {
    try {
      var x = sessionStorage.getItem('nmx_restore');
      sessionStorage.removeItem('nmx_restore');
      if (x) Shiny.setInputValue('nmx_restore', JSON.parse(x));
    } catch (e) {}
  });

  // ---- phone ----
  $('#ctl_text').attr({ autocapitalize: 'off', autocorrect: 'off',
    autocomplete: 'off' });
  // the menu closes once a view is chosen
  $(document).on('shown.bs.tab', function() {
    var m = $('.navbar-collapse.show');
    if (m.length) $('.navbar-toggler, .navbar-toggle').first()[0].click();
  });
  // the keyboard of a phone writes typographic quotes and dashes, which
  // NONMEM does not read
  var plain = { '\\u201c': '\"', '\\u201d': '\"', '\\u201e': '\"', '\\u00ab': '\"',
    '\\u00bb': '\"', '\\u2018': \"'\", '\\u2019': \"'\", '\\u2013': '-',
    '\\u2014': '--', '\\u2026': '...' };
  $(document).on('beforeinput', '#ctl_text', function(e) {
    var o = e.originalEvent;
    if (!o || o.isComposing || !o.data || !(o.data in plain)) return;
    e.preventDefault();
    this.setRangeText(plain[o.data], this.selectionStart, this.selectionEnd, 'end');
    $(this).trigger('input');
  });
});"

.nmx_head <- function() {
  shiny::tags$head(shiny::tags$script(shiny::HTML(.nmx_js)),
                   shiny::tags$style(shiny::HTML(.nmx_css)))
}
