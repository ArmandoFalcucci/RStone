/* RStone, Bag counts: the counting grid, live totals, keys and saving.
   Everything here works only on the Bag counts page (#rc_grid and the
   .rc-ctx bag fields), so data entry's keys are never affected. */
(function () {
  'use strict';
  var saving = false, tally = false;
  function $grid() { return $('#rc_grid'); }
  function cells() { return $grid().find('input.rc-cell'); }
  function val(el) { var v = parseInt(el.value, 10); return isNaN(v) ? 0 : v; }
  function num(s) { var v = parseFloat(String(s || '').replace(',', '.')); return isNaN(v) ? null : v; }
  function fmt(x) { return (Math.round(x * 1000) / 1000).toString(); }
  function esc(s) { return $('<i>').text(s).html(); }
  // A key held down repeats; jQuery doesn't copy the flag, so read it from the browser's event.
  function held(e) { return !!(e.repeat || (e.originalEvent && e.originalEvent.repeat)); }
  function modalOpen() { return $('.modal.in, .modal.show').length > 0; }

  /* ---------- totals ---------- */
  function totals() {
    var $g = $grid(); if (!$g.length) return;
    var rows = {}, colsT = {}, grand = 0;
    cells().each(function () {
      var r = this.getAttribute('data-r'), c = this.getAttribute('data-c'), v = val(this);
      rows[r] = (rows[r] || 0) + v; colsT[c] = (colsT[c] || 0) + v; grand += v;
      this.classList.toggle('rc-zero', v === 0);
    });
    $g.find('td.rc-rt').each(function () { var v = rows[this.getAttribute('data-r')] || 0; this.textContent = v; this.classList.toggle('rc-zero', !v); });
    $g.find('td.rc-ct').each(function () { var v = colsT[this.getAttribute('data-c')] || 0; this.textContent = v; this.classList.toggle('rc-zero', !v); });
    $g.find('td.rc-gt').text(grand);
    var wsum = 0, anyw = false;
    $g.find('input.rc-cellw').each(function () {
      var w = num(this.value); if (w !== null) { wsum += w; anyw = true; }
      // a weight with no pieces counted in its row is flagged straight away
      var r = $(this).closest('tr').find('input.rc-cell').first().attr('data-r');
      var bad = w !== null && w > 0 && !(rows[r] > 0);
      this.classList.toggle('rc-warnw', bad);
      this.title = bad ? 'A weight, but no pieces counted in this row' : '';
    });
    $g.find('td.rc-wt').text(anyw ? fmt(wsum) : '');
    $('#cnt_weight').attr('placeholder', anyw ? fmt(wsum) + ' (sum)' : '');
    // the side panel
    var html = '<div class="rc-big"><span>' + grand + '</span> ' + (grand === 1 ? 'piece' : 'pieces') + '</div>';
    var groups = []; try { groups = JSON.parse($g.attr('data-groups') || '[]'); } catch (e) {}
    var lines = [];
    groups.forEach(function (g) {
      var n = 0; (g.cols || []).forEach(function (c) { n += colsT[String(c)] || 0; });
      if (n) lines.push('<dt>' + esc(g.name) + '</dt><dd>' + n + '</dd>');
    });
    if (lines.length) html += '<dl class="rs-stats">' + lines.join('') + '</dl>';
    var raws = [];
    $g.find('tbody tr').each(function () {
      var r = $(this).find('input.rc-cell').first().attr('data-r'), n = rows[r] || 0;
      if (n) raws.push('<dt>' + esc($(this).find('th.rc-rh').text()) + '</dt><dd>' + n + '</dd>');
    });
    if (raws.length) html += '<dl class="rs-stats rc-raws">' + raws.join('') + '</dl>';
    $('#rc_live').html(html);
  }

  /* ---------- moving around ---------- */
  function cellAt(r, c) { return $grid().find('input.rc-cell[data-r="' + r + '"][data-c="' + c + '"]')[0]; }
  function dims() { var r = 0, c = 0; cells().each(function () { r = Math.max(r, +this.getAttribute('data-r')); c = Math.max(c, +this.getAttribute('data-c')); }); return { r: r + 1, c: c + 1 }; }
  function go(el, dr, dc, wrap) {
    var r = +el.getAttribute('data-r'), c = +el.getAttribute('data-c'), d = dims();
    r += dr; c += dc;
    if (wrap) { if (c >= d.c) { c = 0; r += 1; } if (c < 0) { c = d.c - 1; r -= 1; } }
    if (r < 0 || r >= d.r || c < 0 || c >= d.c) return;
    var t = cellAt(r, c); if (t) t.focus();
  }
  function bump(el, d) { var v = Math.max(0, val(el) + d); el.value = v ? String(v) : ''; el.classList.remove('rc-pulse'); void el.offsetWidth; el.classList.add('rc-pulse'); totals(); }

  // Select a cell's contents as soon as it gets the focus, so typing replaces
  // the count. (Not on a timer: a digit typed straight away would be selected
  // and then overwritten by the next one.) A mouse click would undo the
  // selection on mouseup, so that first mouseup is cancelled.
  $(document).on('focus', 'input.rc-cell, input.rc-cellw', function () { try { this.select(); } catch (e) {} this._rcFocused = true; });
  $(document).on('mouseup', 'input.rc-cell, input.rc-cellw', function (e) { if (this._rcFocused) { e.preventDefault(); this._rcFocused = false; } });
  $(document).on('keydown', 'input.rc-cell, input.rc-cellw', function () { this._rcFocused = false; });
  $(document).on('input', 'input.rc-cell', function () { var c = this.value.replace(/[^0-9]/g, '').replace(/^0+(?=\d)/, ''); if (c !== this.value) this.value = c; totals(); });
  $(document).on('input', 'input.rc-cellw', function () { var c = this.value.replace(/[^0-9.,]/g, ''); if (c !== this.value) this.value = c; totals(); });
  $(document).on('keydown', 'input.rc-cell', function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    var k = e.key;
    if (k === 'ArrowRight') { e.preventDefault(); go(this, 0, 1); }
    else if (k === 'ArrowLeft') { e.preventDefault(); go(this, 0, -1); }
    else if (k === 'ArrowDown') { e.preventDefault(); go(this, 1, 0); }
    else if (k === 'ArrowUp') { e.preventDefault(); go(this, -1, 0); }
    else if (k === 'Enter') { e.preventDefault(); go(this, 0, e.shiftKey ? -1 : 1, true); }
    else if (k === '+' || k === '=' || k === ' ') { e.preventDefault(); if (!held(e)) bump(this, 1); }
    else if (k === '-' || k === '_') { e.preventDefault(); if (!held(e)) bump(this, -1); }
  });
  $(document).on('keydown', 'input.rc-cellw', function (e) {
    if (e.key === 'Enter' || e.key === 'ArrowDown' || e.key === 'ArrowUp') {
      e.preventDefault(); var $w = $grid().find('input.rc-cellw'), i = $w.index(this) + (e.key === 'ArrowUp' || e.shiftKey ? -1 : 1);
      if (i >= 0 && i < $w.length) $w[i].focus(); else if (i >= $w.length) $('#cnt_weight').focus();
    }
  });
  $(document).on('mousedown', 'input.rc-cell', function (e) {
    if (!tally) return;
    e.preventDefault(); this.focus(); bump(this, e.shiftKey ? -1 : 1);
  });
  $(document).on('click', '#cnt_tally', function () {
    tally = !tally; this.setAttribute('aria-pressed', tally ? 'true' : 'false'); this.classList.toggle('on', tally);
    $grid().toggleClass('rc-tallying', tally);
  });

  /* ---------- the bag fields ---------- */
  function ctxEls() { return $('.rc-ctx'); }
  function ctxValue($w) {
    var sel = $w.find('select')[0];
    if (sel && sel.selectize) {
      var typed = sel.selectize.$control_input ? sel.selectize.$control_input.val() : '';
      return (typed && typed.trim()) ? typed.trim() : (sel.selectize.getValue() || '');
    }
    var inp = $w.find('input[type=text], input:not([type])').first(); return inp.length ? inp.val() : '';
  }
  function setCtx($w, v) {
    var sel = $w.find('select')[0];
    if (sel && sel.selectize) { var s = sel.selectize; if (v && !s.options[v]) s.addOption({ value: v, label: v }); s.setValue(v || '', false); if (s.$control_input) s.$control_input.val(''); return; }
    $w.find('input').first().val(v || '').trigger('change');
  }
  function keyWrap() { return $('.rc-ctx.rc-key').first(); }
  function focusKey(select) {
    var $i = keyWrap().find('input').first();
    if ($i.length) { $i[0].focus(); if (select) try { $i[0].select(); } catch (e) {} }
  }
  // Enter in a bag field moves on: next field, then the first cell of the grid.
  $(document).on('keydown', '.rc-ctx input', function (e) {
    if (e.key !== 'Enter' || e.ctrlKey || e.metaKey) return;
    var $w = $(this).closest('.rc-ctx');
    var sel = $w.find('select')[0];
    function next($from) {
      var $all = ctxEls(), i = $all.index($from) + 1;
      if (i < $all.length) { var $n = $all.eq(i), s2 = $n.find('select')[0]; if (s2 && s2.selectize) s2.selectize.focus(); else $n.find('input').first().focus(); }
      else { var c = cellAt(0, 0); if (c) c.focus(); }
    }
    if (sel && sel.selectize && sel.selectize.isOpen && $(this).closest('.selectize-control').length) {
      // let the dropdown take the highlighted option, then move on
      setTimeout(function () { next($w); }, 30); return;
    }
    e.preventDefault(); next($w);
  });

  /* ---------- saving ---------- */
  function payload() {
    var ctx = {}; ctxEls().each(function () { ctx[this.getAttribute('data-field')] = ctxValue($(this)); });
    var cellsV = {}; cells().each(function () { if (this.value !== '') cellsV[this.getAttribute('data-code')] = this.value; });
    var w = {}; $grid().find('input.rc-cellw').each(function () { w[this.getAttribute('data-raw')] = this.value; });
    return { ctx: ctx, cells: cellsV, weights: w, weight: $('#cnt_weight').val(), notes: $('#cnt_notes').val(), t: Date.now() };
  }
  function save() {
    if (saving || !$grid().length) return;
    saving = true; $('#cnt_save').prop('disabled', true).addClass('busy');
    Shiny.setInputValue('cnt_save_bag', payload(), { priority: 'event' });
    setTimeout(function () { if (saving) unlock(); }, 15000);
  }
  function unlock() { saving = false; $('#cnt_save').prop('disabled', false).removeClass('busy'); }
  $(document).on('click', '#cnt_save', function (e) { e.preventDefault(); save(); });
  // Ctrl+S (or Ctrl+Enter) saves the bag, only while the counting page is on screen.
  document.addEventListener('keydown', function (e) {
    if ((e.ctrlKey || e.metaKey) && (e.key === 's' || e.key === 'S' || e.key === 'Enter')) {
      if (!$('.rc-count:visible').length || modalOpen()) return;
      e.preventDefault(); if (!e.repeat) save();
    }
  }, true);

  function clearGrid(keepCarry) {
    cells().val(''); $grid().find('input.rc-cellw').val(''); $('#cnt_weight, #cnt_notes').val('');
    ctxEls().each(function () { if (!(keepCarry && this.getAttribute('data-carry') === '1')) setCtx($(this), ''); });
    totals();
  }
  $(document).on('click', '#cnt_clear', function () { clearGrid(true); Shiny.setInputValue('cnt_cleared', Date.now()); focusKey(false); });

  /* ---------- messages from R ---------- */
  // registered once the page is ready, as rstone.js does
  function on(name, fn) { $(function () { Shiny.addCustomMessageHandler(name, fn); }); }
  var pendingLoad = null;
  function applyLoad(m) {
    if (!$grid().length) { pendingLoad = m; return; }
    clearGrid(false);
    ctxEls().each(function () { setCtx($(this), (m.ctx || {})[this.getAttribute('data-field')] || ''); });
    cells().each(function () { var v = (m.cells || {})[this.getAttribute('data-code')]; this.value = v ? String(v) : ''; });
    $grid().find('input.rc-cellw').each(function () { this.value = (m.weights || {})[this.getAttribute('data-raw')] || ''; });
    $('#cnt_weight').val(m.weight || ''); $('#cnt_notes').val(m.notes || ''); totals();
    setTimeout(function () { var c = cellAt(0, 0); if (c) c.focus(); }, 60);
  }
  window.rcGridReady = function () { totals(); if (pendingLoad) { var m = pendingLoad; pendingLoad = null; applyLoad(m); } };
  on('rc_load', applyLoad);
  on('rc_clear', function (m) { clearGrid(true); });
  on('rc_unlock', function (m) { unlock(); });
  on('rc_saved', function (m) {
    unlock(); clearGrid(true);
    ctxEls().each(function () { var f = this.getAttribute('data-field'); if (m.carry && f in m.carry) setCtx($(this), m.carry[f]); });
    if (m.nxt) setCtx(keyWrap(), m.nxt);
    focusKey(true);
  });
  on('rc_setval', function (m) { var el = document.getElementById(m.id); if (el) el.value = m.value; });
  // after adding a column, show the right-hand end of the table, where it is
  on('rc_scroll_table', function (m) { setTimeout(function () { $('#' + m.id + ' .dataTables_scrollBody').scrollLeft(100000); }, 500); });
  // the menu item is there only when Bag counts is switched on in Settings
  on('rstone_counts_menu', function (m) { document.body.classList.toggle('rs-counts-on', !!m.on); });
  // a new grid gets its totals when its page is first shown
  $(document).on('shown.bs.tab', 'a[data-value="count"]', function () { totals(); });
  // Setup tables: Enter finishes editing a cell (the table itself only does so
  // when the cell loses the focus)
  $(document).on('keydown', '#cnt_st_ctx td input, #cnt_st_raw td input, #cnt_st_cat td input', function (e) {
    if (e.key === 'Enter') { e.preventDefault(); this.blur(); }
  });
  // Match your schema: the change and what it's changed to go with the click
  $(document).on('click', '.rc-match-btn', function (e) {
    e.preventDefault();
    var $b = $(this), $sel = $b.closest('.rc-match-row').find('select.rc-match-pick');
    Shiny.setInputValue('cnt_match_do', { kind: $b.attr('data-kind'), from: $b.attr('data-from') || '',
      attr: $b.attr('data-attr') || '', to: $sel.length ? ($sel.val() || '') : '', t: Date.now() }, { priority: 'event' });
  });
  // Add an attribute column: the name goes with the click, so nothing typed is lost
  function addAttr() { var el = document.getElementById('cnt_st_attr_name'); if (!el) return;
    Shiny.setInputValue('cnt_st_attr_add_go', { name: el.value, t: Date.now() }, { priority: 'event' }); }
  $(document).on('click', '#cnt_st_attr_add', function (e) { e.preventDefault(); addAttr(); });
  $(document).on('keydown', '#cnt_st_attr_name', function (e) { if (e.key === 'Enter') { e.preventDefault(); addAttr(); } });
})();
