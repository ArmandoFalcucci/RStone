/* RStone - browser-side behaviour
   ------------------------------------------------------------------
   - appearance: theme, highlight colour, text size, spacing, touch mode
   - data-entry wizard: Enter / Shift+Enter / Esc, option keys (1-9, 0, a-z),
     clicking the record panel or section strip to go back to a field,
     on-screen number pad, save confirmation (+ optional sound)
   - keyboard shortcut help (press ?)
*/
$(function () {

  /* ================= new versions ================= */
  // Looks up the number of the latest release on GitHub and, if it's newer
  // than this copy, says so under the menu. Nothing is downloaded. Without a
  // connection, or if GitHub doesn't answer, nothing is shown.
  function isNewer(latest, mine) {
    var a = latest.split('.').map(Number), b = mine.split('.').map(Number);
    for (var i = 0; i < Math.max(a.length, b.length); i++) {
      var d = (a[i] || 0) - (b[i] || 0);
      if (d) return d > 0;
    }
    return false;
  }
  var releaseAsked = false, releaseOn = false;
  function releaseNotice(on) {
    var $n = $('#rs_update');
    releaseOn = on;
    $n.toggleClass('is-on', on && $n.hasClass('is-newer'));
    if (!on || releaseAsked || !$n.length || !window.fetch) return;
    releaseAsked = true;
    fetch($n.attr('data-releases'), { headers: { Accept: 'application/vnd.github+json' } })
      .then(function (r) { return r.ok ? r.json() : {}; })
      .then(function (rel) {
        var v = /^v?(\d+(?:\.\d+)*)$/.exec(rel.tag_name || '');
        if (!v || !isNewer(v[1], String($n.attr('data-version')))) return;
        $n.find('.rs-update-text').text('RStone ' + v[1] + ' is out.');
        $n.addClass('is-newer').toggleClass('is-on', releaseOn);
      })
      .catch(function () { /* offline: nothing to say */ });
  }

  /* ================= appearance ================= */
  var root = document.documentElement;
  function applyAppearance(a) {
    if (!a) return;
    var b = document.body;
    b.classList.toggle('dark', a.theme === 'dark');
    ['s', 'm', 'l', 'xl'].forEach(function (s) { b.classList.remove('rs-size-' + s); });
    b.classList.add('rs-size-' + (a.text_size || 'm'));
    b.classList.toggle('rs-compact', a.density === 'compact');
    b.classList.toggle('rs-touch', !!a.touch);
    b.classList.toggle('rs-keyhints', a.key_hints !== false);
    window.RSTONE_FEEDBACK = a.feedback || 'flash';
    releaseNotice(a.update_check !== false);
    var p = a.palette || {};
    if (p.accent) {
      root.style.setProperty('--rs-accent', p.accent);
      root.style.setProperty('--rs-on-accent', p.on_accent);
      root.style.setProperty('--rs-accent-soft-lt', p.soft);
      root.style.setProperty('--rs-accent-soft-dk', p.soft_dk);
      root.style.setProperty('--rs-accent-line', p.line);
      root.style.setProperty('--rs-accent-text-lt', p.text);
      root.style.setProperty('--rs-accent-text-dk', p.text_dk);
      $('.rs-swatch').each(function () {
        $(this).toggleClass('on', ($(this).data('color') || '').toUpperCase() === p.accent.toUpperCase());
      });
      $('#set_accent_custom').val(p.accent.toLowerCase());
    }
  }
  Shiny.addCustomMessageHandler('rstone_appearance', applyAppearance);
  // v6 compatibility
  Shiny.addCustomMessageHandler('rstone_set_theme', function (theme) {
    document.body.classList.toggle('dark', theme === 'dark');
  });

  $(document).on('click', '.rs-swatch', function (e) {
    e.preventDefault();
    Shiny.setInputValue('set_accent', $(this).data('color'), { priority: 'event' });
  });
  $(document).on('change', '#set_accent_custom', function () {
    Shiny.setInputValue('set_accent', this.value, { priority: 'event' });
  });

  /* ================= save confirmation ================= */
  var audioCtx = null;
  function tone(freqs, dur, type, gain) {
    try {
      audioCtx = audioCtx || new (window.AudioContext || window.webkitAudioContext)();
      var t = audioCtx.currentTime;
      freqs.forEach(function (f, i) {
        var o = audioCtx.createOscillator(), g = audioCtx.createGain();
        o.type = type || 'sine'; o.frequency.value = f;
        g.gain.setValueAtTime(0.0001, t + i * dur);
        g.gain.exponentialRampToValueAtTime(gain || 0.09, t + i * dur + 0.01);
        g.gain.exponentialRampToValueAtTime(0.0001, t + (i + 1) * dur);
        o.connect(g); g.connect(audioCtx.destination);
        o.start(t + i * dur); o.stop(t + (i + 1) * dur + 0.02);
      });
    } catch (e) { /* audio not available - ignore */ }
  }
  var $stamp = $('<div class="rs-stamp" role="status" aria-live="polite">' +
                 '<div class="tick" aria-hidden="true">&#10003;</div>' +
                 '<div><div class="what">Saved</div><div class="id"></div></div></div>').appendTo('body');
  var stampTimer = null;
  Shiny.addCustomMessageHandler('rstone_saved', function (m) {
    var mode = window.RSTONE_FEEDBACK || 'flash';
    if (mode === 'off') return;
    $stamp.find('.what').text(m.what || 'Saved');
    $stamp.find('.id').text(m.id || '');
    $stamp.addClass('show');
    clearTimeout(stampTimer);
    stampTimer = setTimeout(function () { $stamp.removeClass('show'); }, 1100);
    if (mode === 'sound') tone([740, 988], 0.07, 'sine', 0.08);
  });
  Shiny.addCustomMessageHandler('rstone_error_sound', function (m) {
    if ((window.RSTONE_FEEDBACK || 'flash') === 'sound') tone([196, 165], 0.12, 'square', 0.04);
  });

  /* ================= keyboard help ================= */
  var $help = $('#rs_help');
  function helpOpen() { return $help.hasClass('open'); }
  function toggleHelp(on) {
    var open = (on === undefined) ? !helpOpen() : on;
    $help.toggleClass('open', open).attr('aria-hidden', open ? 'false' : 'true');
    if (open) $help.find('.rs-help').attr('tabindex', '-1').focus();
  }
  $(document).on('click', '.rs-open-help', function (e) { e.preventDefault(); toggleHelp(true); });
  // A box that opens and closes: a click anywhere on its header does it
  $(document).on('click', '.rs-collapsible > .box > .box-header', function (e) {
    if ($(e.target).closest('.box-tools').length) return;
    $(this).find('.box-tools [data-widget="collapse"]').first().trigger('click');
  });
  $help.on('click', function (e) { if (e.target === this || $(e.target).closest('.rs-close-help').length) toggleHelp(false); });

  /* ================= data-entry wizard ================= */
  var _justRendered = false;
  var _selectizeBoundCard = null;
  var _szPickedAt = 0;   // when a dropdown option was last chosen
  var _szOpenAtEsc = false;
  // Note whether a dropdown's list was open when Esc was pressed (seen before
  // the dropdown closes it): then Esc only closes the list.
  document.addEventListener('keydown', function (e) {
    if (e.key !== 'Escape') return;
    var $ctl = $(e.target).closest('.selectize-control');
    var sel = $ctl.length ? $ctl.siblings('select.selectized')[0] : null;
    _szOpenAtEsc = !!(sel && sel.selectize && sel.selectize.isOpen);
  }, true);
  // Shift+Enter in a dropdown goes back, before the dropdown can take it as
  // "choose the highlighted option".
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Enter' && e.shiftKey && $(e.target).closest('.wiz-card .selectize-control').length) {
      e.preventDefault(); e.stopPropagation(); commitBack();
    }
  }, true);

  function $card() { return $('.wiz-card:visible').first(); }
  function modalOpen() { return $('.modal.in, .modal.show').length > 0 || figOpen(); }

  /* Figure shown with a question (FIGURE= in the schema): a pop-up that
     Esc, the Close button or a click outside the picture closes. */
  var $fig = null;
  function figOpen() { return !!($fig && $fig.hasClass('open')); }
  function closeFigure() {
    if (!figOpen()) return;
    $fig.removeClass('open').attr('aria-hidden', 'true');
    setTimeout(focusCurrent, 30);
  }
  function openFigure(btn) {
    if (!$fig) {
      $fig = $('<div id="rs_figure" class="rs-overlay rs-figure" role="dialog" aria-modal="true" aria-hidden="true">' +
        '<div class="rs-figure-box"><div class="rs-figure-head"><h3 class="rs-figure-title"></h3>' +
        '<button type="button" class="rs-figure-close">Close <span class="kc">Esc</span></button></div>' +
        '<div class="rs-figure-body"><img alt=""><p class="rs-figure-missing"></p></div>' +
        '<p class="rs-figure-caption"></p></div></div>').appendTo('body');
      $fig.on('click', function (e) {
        if (e.target === this || $(e.target).closest('.rs-figure-close').length) closeFigure();
      });
      $fig.on('click', 'img', function () { $(this).toggleClass('zoomed'); });
    }
    var $b = $(btn), src = $b.attr('data-src') || '', cap = $b.attr('data-caption') || '';
    $fig.find('.rs-figure-title').text($b.attr('data-title') || 'Figure');
    $fig.find('img').removeClass('zoomed').attr('alt', cap || ($b.attr('data-title') || 'Figure'))
        .attr('src', src).toggle(!!src);
    $fig.find('.rs-figure-missing').text($b.attr('data-missing') || '').toggle(!src);
    $fig.find('.rs-figure-caption').text(cap).toggle(!!cap);
    $fig.addClass('open').attr('aria-hidden', 'false');
    try { $fig.find('.rs-figure-close')[0].focus({ preventScroll: true }); } catch (e) {}
  }
  $(document).on('click', '.wiz-fig-btn', function (e) { e.preventDefault(); openFigure(this); });

  /* Any dialog takes the keyboard focus when it opens (unless something in it
     already has it), so Esc closes it even if the data-entry box had the focus.
     Only the dialog itself is focused, never a button, so Enter can't confirm
     something like Delete by accident. */
  $(document).on('shown.bs.modal', '#shiny-modal', function () {
    if (!$.contains(this, document.activeElement)) { try { this.focus({ preventScroll: true }); } catch (e) {} }
  });
  document.addEventListener('keydown', function (e) {
    if (e.key !== 'Escape') return;
    var $m = $('#shiny-modal.in, #shiny-modal.show');
    if (!$m.length || $.contains($m[0], document.activeElement) || $m.attr('data-backdrop') === 'static') return;
    e.preventDefault(); e.stopImmediatePropagation();   // this Esc must not also skip a question
    $m.modal('hide');
  }, true);

  /* Put the focus on a message dialog's button, so Enter or Esc closes it */
  Shiny.addCustomMessageHandler('rstone_focus_modal', function (m) {
    setTimeout(function () {
      var $b = $('.modal.in .modal-footer .btn, .modal.show .modal-footer .btn').last();
      if ($b.length) { try { $b[0].focus(); } catch (e) {} }
    }, 350);
  });

  function getDomVal() {
    var $c = $card(); if (!$c.length) return null;
    var $hid = $c.find('input[type=hidden]#wiz_input').first();
    if ($hid.length) return $hid.val();
    var $sel = $c.find('select.selectized').first();
    if ($sel.length && $sel[0].selectize) return $sel[0].selectize.getValue();
    var $i = $c.find('input[type=text], input[type=number], textarea').first();
    if ($i.length) return $i.val();
    return null;
  }
  function pushLive() {
    var v = getDomVal();
    Shiny.setInputValue('wiz_live', { v: (v == null ? '' : v), t: Date.now() }, { priority: 'event' });
  }
  /* Every answer says which question it was given for (the card's token), so a
     second Enter or click that arrives after RStone has already moved on is
     ignored instead of answering the next question. w: the yellow warning was
     on screen, so this press can keep a warned value. */
  function cardToken() { return $card().attr('data-token') || ''; }
  function commitAndAdvance(value) {
    Shiny.setInputValue('wiz_pick', { v: (value == null ? '' : value), k: cardToken(),
                                      w: $card().find('.wiz-warning').length > 0, t: Date.now() },
                        { priority: 'event' });
  }
  function commitBack() { Shiny.setInputValue('wiz_back', { k: cardToken(), t: Date.now() }, { priority: 'event' }); }
  function commitSkip() { Shiny.setInputValue('wiz_skip', { k: cardToken(), t: Date.now() }, { priority: 'event' }); }

  /* A key held down repeats. In data entry that would answer question after
     question, so a repeated Enter, Esc or option key is ignored. Holding a key
     while typing in a box (000, Backspace) still works. */
  document.addEventListener('keydown', function (e) {
    if (!e.repeat || !$card().length) return;
    var inText = $(e.target).is('input[type=text], input[type=number], input:not([type]), textarea');
    if (e.key === 'Enter' || e.key === 'Escape' || (!inText && e.key && e.key.length === 1)) {
      e.preventDefault(); e.stopImmediatePropagation();
    }
  }, true);
  /* The second click of a double-click lands on the next question's card. */
  document.addEventListener('click', function (e) {
    if (e.detail > 1 && $(e.target).closest('.wiz-opt-btn, #btn_next, #btn_skip, #btn_back').length) {
      e.preventDefault(); e.stopImmediatePropagation();
    }
  }, true);

  /* Settings -> Data entry: with "choose", Enter on a list with nothing chosen
     yet does nothing, so a habitual Enter can't record the first option. */
  function chooseMode() { return $card().attr('data-enter') === 'choose'; }
  /* In a dropdown, selectize highlights the first option whenever it refreshes
     the list (on focus, on open, after typing); in choose mode, with nothing
     chosen and nothing typed, take that highlight away again. */
  function szUnhighlight(sz) {
    if (!sz || !chooseMode() || sz.getValue() || sz.$control_input.val()) return;
    try { sz.setActiveOption(null); } catch (e) {}
  }
  function nudgeChoose() {
    var $c = $card(); if (!$c.length) return;
    var $h = $c.find('.wiz-choose-hint');
    if (!$h.length) {
      $h = $('<div class="wiz-hint wiz-choose-hint" role="status"></div>')
        .text("Choose an option first: press its key, use the arrow keys, or click it.");
      $c.find('.wiz-input').after($h);
    }
    $h.removeClass('flash'); void $h[0].offsetWidth; $h.addClass('flash');
  }

  function focusCurrent() {
    var $c = $card(); if (!$c.length || modalOpen()) return;
    var $btnSel = $c.find('.wiz-opt-btn.selected').first();
    var $btnFirst = $c.find('.wiz-opt-btn').first();
    if ($btnSel.length) { try { $btnSel[0].focus({ preventScroll: true }); } catch (e) {} return; }
    if ($btnFirst.length && chooseMode()) {
      try { $c.find('.wiz-buttons')[0].focus({ preventScroll: true }); } catch (e) {} return;
    }
    if ($btnFirst.length) { try { $btnFirst[0].focus({ preventScroll: true }); } catch (e) {} return; }
    var sel = $c.find('select.selectized')[0];
    if (sel && sel.selectize) {
      try { sel.selectize.focus(); if (!document.body.classList.contains('rs-touch')) sel.selectize.open(); } catch (e) {}
      szUnhighlight(sel.selectize);
      return;
    }
    var $i = $c.find('.wiz-input input:not([type=hidden]):not([type=file]), .wiz-input textarea').first();
    if ($i.length) {
      var el = $i[0];
      try {
        el.focus({ preventScroll: true });
        if (el.select && el.type !== 'number') el.select();
      } catch (e) {}
    }
  }

  function bindSelectize() {
    var $c = $card(); if (!$c.length) return;
    var card = $c[0];
    if (_selectizeBoundCard === card) return;
    _selectizeBoundCard = card;
    var $sel = $c.find('select.selectized').first();
    if (!$sel.length || !$sel[0].selectize) return;
    var sz = $sel[0].selectize;
    // selectize re-highlights the first option every time it refreshes the
    // list (focus, open, typing), sometimes a moment after focus; catch them all
    if (!sz._rsWrapped) {
      var refresh = sz.refreshOptions;
      sz.refreshOptions = function () { var r = refresh.apply(sz, arguments); szUnhighlight(sz); return r; };
      sz._rsWrapped = true;
    }
    sz.off('item_add');
    sz.on('item_add', function (value) {
      if (_justRendered) return;
      if (!value || value === '') return;
      _szPickedAt = Date.now();
      try { sz.close(); sz.blur(); } catch (e) {}
      pushLive();
      commitAndAdvance(value);
    });
  }

  $(document).on('shiny:value', function (e) {
    if (e.name === 'wizard_ui') {
      _justRendered = true;
      _selectizeBoundCard = null;
      setTimeout(function () {
        bindSelectize();
        focusCurrent();
        pushLive();
        setTimeout(function () { _justRendered = false; }, 80);
      }, 60);
    }
  });

  $(document).on('input', '.wiz-input input, .wiz-input textarea', function () { pushLive(); });

  function pickButton($b) {
    if (_justRendered || !$b.length) return;
    var v = $b.attr('data-value');
    $b.closest('.wiz-buttons').find('.wiz-opt-btn').removeClass('selected');
    $b.addClass('selected pressed');
    setTimeout(function () { $b.removeClass('pressed'); }, 120);
    $b.closest('.wiz-buttons').find('input[type=hidden]#wiz_input').val(v);
    pushLive();
    commitAndAdvance(v);
  }
  $(document).on('click', '.wiz-opt-btn', function (e) { e.preventDefault(); pickButton($(this)); });

  /* Option definitions (from a MENU_FILE with a definition column) */
  function showDef(el) {
    var $d = $('#wiz_def'); if (!$d.length) return;
    var def = el ? $(el).attr('data-def') : null;
    if (!def) {
      var $sel = $d.closest('.wiz-card').find('.wiz-opt-btn.selected');
      def = $sel.attr('data-def');
    }
    if (def) $d.text(def);
    else $d.empty().append($('<span class="muted"></span>').text($d.attr('data-empty') || ''));
  }
  $(document).on('focus mouseenter', '.wiz-opt-btn', function () { showDef(this); });
  $(document).on('mouseleave', '.wiz-opt-btn', function () {
    var f = document.activeElement;
    showDef($(f).hasClass('wiz-opt-btn') ? f : null);
  });

  // Data entry: keep the newest answer in view in the "This record" list.
  // A re-render replaces the list, so put back the previous scroll position
  // first, then move only as far as needed to show the answer.
  var _recScroll = 0;
  function keepAnswerInView() {
    var box = document.querySelector('#summary_ui .rs-rows');
    if (!box || box.scrollHeight <= box.clientHeight + 1) return;
    box.scrollTop = _recScroll;
    var row = box.querySelector('.rs-row.live') || box.querySelector('.rs-row.anchor');
    var top = 0;
    if (row) {
      var pad = row.offsetHeight * 0.6;
      var rTop = row.getBoundingClientRect().top - box.getBoundingClientRect().top + box.scrollTop,
          rBot = rTop + row.offsetHeight;
      if (rBot + pad > box.scrollTop + box.clientHeight) top = rBot + pad - box.clientHeight;
      else if (rTop - pad < box.scrollTop) top = rTop - pad;
      else return;
    }
    var reduce = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    box.scrollTo({ top: Math.max(0, top), behavior: reduce ? 'auto' : 'smooth' });
  }
  document.addEventListener('scroll', function (e) {
    var t = e.target;
    if (t && t.classList && t.classList.contains('rs-rows') && t.closest('#summary_ui'))
      t.classList.toggle('scrolled', t.scrollTop > 2);
  }, true);
  $(document).on('shiny:value', function (e) {
    if (e.name !== 'summary_ui') return;
    var box = document.querySelector('#summary_ui .rs-rows');
    _recScroll = box ? box.scrollTop : 0;
    setTimeout(keepAnswerInView, 0);
  });

  // Copy buttons (Cite RStone)
  $(document).on('click', '.rs-copy', function () {
    var $b = $(this), el = document.getElementById($b.attr('data-copy'));
    if (!el) return;
    var done = function () { var t = $b.html(); $b.text('Copied'); setTimeout(function () { $b.html(t); }, 1400); };
    if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(el.innerText).then(done);
    else { var r = document.createRange(); r.selectNodeContents(el); var s = window.getSelection(); s.removeAllRanges(); s.addRange(r);
           try { document.execCommand('copy'); done(); } catch (e) {} s.removeAllRanges(); }
  });

  // Report builder: buttons and tick boxes of each item
  $(document).on('click', '.rs-rb-btn', function (e) {
    e.preventDefault();
    Shiny.setInputValue('builder_action', { action: $(this).attr('data-act'), id: $(this).attr('data-id'), t: Date.now() }, { priority: 'event' });
  });
  $(document).on('change', '.rs-rb-inc', function () {
    Shiny.setInputValue('builder_action', { action: 'inc', id: $(this).attr('data-id'), value: this.checked, t: Date.now() }, { priority: 'event' });
  });

  // Data quality: a record ID opens that record in the edit dialog
  $(document).on('click', '.rs-dq-id', function (e) {
    e.preventDefault();
    Shiny.setInputValue('dq_open', { id: $(this).attr('data-id'), t: Date.now() }, { priority: 'event' });
  });

  $(document).on('keydown', '.wiz-buttons', function (e) {
    if (e.target !== this) return;                       // a button has the focus
    var $btns = $(this).find('.wiz-opt-btn');
    if (e.key === 'ArrowRight' || e.key === 'ArrowDown') {
      e.preventDefault(); try { $btns.first()[0].focus({ preventScroll: true }); } catch (err) {}
    } else if (e.key === 'ArrowLeft' || e.key === 'ArrowUp') {
      e.preventDefault(); try { $btns.last()[0].focus({ preventScroll: true }); } catch (err) {}
    } else if (e.key === 'Enter' && !e.shiftKey) {
      e.preventDefault(); nudgeChoose();
    } else if (e.key === 'Escape') {
      if (helpOpen()) return;
      e.preventDefault(); commitSkip();
    }
  });

  $(document).on('keydown', '.wiz-opt-btn', function (e) {
    var $btns = $(this).closest('.wiz-buttons').find('.wiz-opt-btn');
    var idx = $btns.index(this);
    var next = null;
    if (e.key === 'ArrowRight') {
      next = $btns.eq((idx + 1) % $btns.length);
    } else if (e.key === 'ArrowLeft') {
      next = $btns.eq((idx - 1 + $btns.length) % $btns.length);
    } else if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
      var r0 = this.getBoundingClientRect();
      var cx0 = r0.left + r0.width / 2, cy0 = r0.top + r0.height / 2;
      var best = null, bestScore = Infinity, self = this;
      $btns.each(function () {
        if (this === self) return;
        var r = this.getBoundingClientRect();
        var dy = (r.top + r.height / 2) - cy0;
        if (e.key === 'ArrowDown' && dy <= 5) return;
        if (e.key === 'ArrowUp' && dy >= -5) return;
        var score = Math.abs(dy) * 1.2 + Math.abs((r.left + r.width / 2) - cx0);
        if (score < bestScore) { bestScore = score; best = this; }
      });
      if (best) next = $(best);
    } else if (e.key === 'Enter' && e.shiftKey) {
      e.preventDefault(); commitBack(); return;
    } else if (e.key === 'Enter' || e.key === ' ') {
      e.preventDefault(); pickButton($(this)); return;
    } else if (e.key === 'Escape') {
      if (helpOpen()) return;
      e.preventDefault(); commitSkip(); return;
    }
    if (next && next.length) {
      e.preventDefault();
      try { next[0].focus({ preventScroll: true }); } catch (err) {}
    }
  });

  $(document).on('keydown', '.wiz-input input[type=text], .wiz-input input[type=number], .wiz-input textarea', function (e) {
    var isTextarea = this.tagName.toLowerCase() === 'textarea';
    if (e.key === 'Enter' && !e.shiftKey && $(this).closest('.selectize-control').length) {
      // A dropdown's search box: choosing an option already answered and moved
      // on (the same Enter must not also answer the next question). With nothing
      // typed, Enter keeps the current choice; unmatched text does nothing.
      e.preventDefault();
      if (Date.now() - _szPickedAt < 400 || this.value.trim() !== '') return;
      if (chooseMode() && !getDomVal()) { nudgeChoose(); return; }
      commitAndAdvance(getDomVal());
    } else if ((e.key === 'ArrowDown' || e.key === 'ArrowUp') && chooseMode() &&
               $(this).closest('.selectize-control').length) {
      // with nothing highlighted, the arrows start from the first (or last) option
      var sel = $(this).closest('.selectize-control').siblings('select.selectized')[0];
      var sz = sel && sel.selectize;
      if (sz && sz.isOpen && !sz.$activeOption) {
        var $o = sz.$dropdown_content.find('[data-selectable]');
        var $t = e.key === 'ArrowDown' ? $o.first() : $o.last();
        if ($t.length) { e.preventDefault(); sz.setActiveOption($t, true, false); }
      }
    } else if (e.key === 'Enter' && !e.shiftKey) {
      e.preventDefault(); commitAndAdvance(this.value);
    } else if (e.key === 'Enter' && e.shiftKey && !isTextarea) {
      e.preventDefault(); commitBack();
    } else if (e.key === 'Escape' && !isTextarea) {
      e.preventDefault();
      if ($(this).closest('.selectize-control').length && (_szOpenAtEsc || this.value !== '')) {
        // first Esc in a dropdown closes its list and clears what was typed
        var sel = $(this).closest('.selectize-control').siblings('select.selectized')[0];
        if (sel && sel.selectize) { try { sel.selectize.setTextboxValue(''); sel.selectize.close(); } catch (err) {} }
        return;
      }
      commitSkip();
    }
  });

  $(document).on('click', '#btn_next', function (e) { e.preventDefault(); commitAndAdvance(getDomVal()); });
  $(document).on('click', '#btn_back', function (e) { e.preventDefault(); commitBack(); });
  $(document).on('click', '#btn_skip', function (e) { e.preventDefault(); commitSkip(); });

  /* Go back to a field: click a row in "This record" or a finished section */
  $(document).on('click', 'button.rs-row[data-f]', function (e) {
    e.preventDefault();
    Shiny.setInputValue('wiz_jump', { f: $(this).attr('data-f'), t: Date.now() }, { priority: 'event' });
  });
  $(document).on('click', '.wiz-sec.done', function (e) {
    e.preventDefault();
    Shiny.setInputValue('wiz_jump_section', { s: $(this).attr('data-sec'), t: Date.now() }, { priority: 'event' });
  });

  /* On-screen number pad (touch mode) */
  $(document).on('click', '.wiz-keypad button', function (e) {
    e.preventDefault();
    var $i = $card().find('.wiz-input input[type=text]').first();
    if (!$i.length) return;
    var k = $(this).attr('data-k'), v = $i.val() || '';
    if (k === 'back') v = v.slice(0, -1);
    else if (k === '.') { if (v.indexOf('.') < 0) v = (v === '' ? '0' : v) + '.'; }
    else v = v + k;
    $i.val(v).trigger('input');
  });

  /* Global keys */
  $(document).on('keydown', function (e) {
    var $t = $(e.target);
    var inText = $t.is('input:not([type=hidden]):not([type=radio]):not([type=checkbox]), textarea, select, [contenteditable=true]');
    var inField = inText || $t.hasClass('wiz-opt-btn');

    if (helpOpen()) {
      if (e.key === 'Escape' || e.key === '?') { e.preventDefault(); e.stopImmediatePropagation(); toggleHelp(false); }
      return;
    }
    if (figOpen()) {
      if (e.key === 'Escape') { e.preventDefault(); e.stopImmediatePropagation(); closeFigure(); }
      else if (e.key === 'Tab') { e.preventDefault(); }   // keep the focus in the pop-up
      return;
    }
    if (e.key === '?' && !inText) { e.preventDefault(); toggleHelp(true); return; }

    // option keys: 1-9, 0, then letters, as printed on each option
    if (!inText && !e.ctrlKey && !e.metaKey && !e.altKey && !modalOpen() && e.key && e.key.length === 1) {
      var $c = $card();
      if ($c.length) {
        var key = e.key.toLowerCase();
        var $b = $c.find('.wiz-opt-btn').filter(function () { return $(this).attr('data-key') === key; }).first();
        if ($b.length) { e.preventDefault(); pickButton($b); return; }
      }
    }
    if (e.key === 'Enter' && e.shiftKey && !inField && $card().length && !modalOpen()) {
      e.preventDefault(); commitBack(); return;
    }
    if ((e.ctrlKey || e.metaKey) && (e.key === 'd' || e.key === 'D')) {
      // Works from the question's own box too (that's where the focus is after
      // a save), but not in other text fields or while a dialog is open.
      if (modalOpen() || (inText && !$(e.target).closest('.wiz-card').length)) return;
      e.preventDefault();
      Shiny.setInputValue('wiz_dup_last', Date.now(), { priority: 'event' });
    }
  });
});

// If the connection to R is lost (R stopped, the computer slept, the laptop
// lid was closed for a long time), say so plainly and offer a reload. Saved
// records are on disk, so nothing that was saved is lost.
(function () {
  function showLost() {
    if (document.getElementById('rs-lost')) return;
    var d = document.createElement('div');
    d.id = 'rs-lost'; d.setAttribute('role', 'alertdialog');
    d.innerHTML = '<div class="rs-lost-box"><h4>RStone has lost its connection to R</h4>' +
      '<p>The records you saved are safe in the data file. Answers to a record that wasn\u2019t saved yet may need to be given again.</p>' +
      '<p>Click <b>Reload</b> to carry on. If RStone doesn\u2019t come back, R has stopped: run <code>shiny::runApp()</code> again in RStudio.</p>' +
      '<button type="button" class="btn btn-primary" id="rs-lost-reload">Reload</button></div>';
    document.body.appendChild(d);
    document.getElementById('rs-lost-reload').onclick = function () { location.reload(); };
  }
  $(document).on('shiny:disconnected', showLost);
  // A small sign of life every 50 seconds, so an idle connection isn't dropped.
  setInterval(function () {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('rs_alive', Date.now());
  }, 50000);
})();

// Schema file editor (Ace, when shinyAce is installed): RStone's schema format
// in colour, and the text sent to R as soon as the editor loses focus, so
// Validate and Apply & save always get what was just typed.
(function () {
  function cfgMode() {
    var oop = ace.require('ace/lib/oop');
    var TextMode = ace.require('ace/mode/text').Mode;
    var TextRules = ace.require('ace/mode/text_highlight_rules').TextHighlightRules;
    function Rules() {
      var eol = { token: 'text', regex: '$', next: 'start' };
      this.$rules = {
        start: [
          { token: 'comment', regex: '^\\s*;.*$' },
          { token: 'rs-section', regex: '^\\s*\\[\\*.*\\*\\]\\s*$' },
          { token: 'rs-field', regex: '^\\s*\\[[^\\]]+\\]\\s*$' },
          { token: ['rs-key', 'rs-eq'], regex: '^(\\s*(?:CONDITION\\d*|REQUIRED_IF|CHECK\\d*)\\s*)(=)', next: 'rule', caseInsensitive: true },
          { token: ['rs-key', 'rs-eq'], regex: '^(\\s*[A-Za-z_][A-Za-z0-9_]*\\s*)(=)', next: 'value' },
          { defaultToken: 'text' }
        ],
        value: [eol, { defaultToken: 'text' }],
        rule: [eol,
          { token: 'rs-op', regex: '\\b(?:NOT|OR|IF)\\b' },
          { token: 'rs-quote', regex: "'[^']*'" },
          { token: 'rs-op', regex: '\\|', next: 'message' },
          { defaultToken: 'text' }],
        message: [eol, { defaultToken: 'rs-message' }]
      };
      this.normalizeRules();
    }
    oop.inherits(Rules, TextRules);
    function Mode() { TextMode.call(this); this.HighlightRules = Rules; this.$id = 'ace/mode/rstone_cfg'; }
    oop.inherits(Mode, TextMode);
    return new Mode();
  }
  function setUp() {
    var $el = $('#schema_text.shiny-ace');
    var ed = $el.length ? $el.data('aceEditor') : null;
    if (!ed || !window.ace) return false;
    if ($el.data('rsReady')) return true;
    $el.data('rsReady', true);
    try { ed.session.setMode(cfgMode()); } catch (e) { if (window.console) console.log('RStone: schema colours off', e); }
    ed.setOption('indentedSoftWrap', false);
    ed.on('blur', function () { Shiny.setInputValue('schema_text', ed.getValue()); });
    return true;
  }
  $(document).on('shiny:connected', function () {
    var n = 0, t = setInterval(function () { if (setUp() || ++n > 100) clearInterval(t); }, 300);
  });
  // The editor is drawn while its tab is hidden: resize it when the tab opens.
  $(document).on('shown.bs.tab', 'a', function () {
    var ed = $('#schema_text.shiny-ace').data('aceEditor'); if (ed) ed.resize(true);
  });
})();
