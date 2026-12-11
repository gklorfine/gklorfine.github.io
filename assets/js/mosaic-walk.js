/* Step-through for the /mosaic/ page. The frames are rendered by ggmosaic2
   (_scripts/mosaic-frames.R): s<k> is step k at rest, t1-<ff> the move from
   the observed tiles (step 1) to the expected ones (step 2). The move plays
   between steps 1 and 2, and in reverse on the way from step 2 to the shaded
   observed tiles of step 3; other changes (and reduced motion) cross-fade.
   The table's columns are sized to sit over the plot's columns (mosaic.json);
   tabs switch it between observed counts, expected counts and Pearson
   residuals (shaded with the plot's own colours). Each step picks a default
   view, and highlights what it uses when that view is showing.
   Hovering (or tapping) a tile shows its cell's name beside the pointer,
   outlines the tile and highlights its cell in the table. Hovering a table
   cell does the reverse, without the name: it outlines the cell and its tile.
   A hair total outlines its column, an eye total every tile of that eye
   colour, and the overall total the whole plot. Tile boxes come from
   mosaic.json. */
(function () {
  'use strict';
  var STAGES = 4, MOVE = 1, FRAMES = 18, FRAME_MS = 33;
  var VIEW = ['obs', 'obs', 'exp', 'res'];   /* default table view per step */

  function init(root) {
    if (root.getAttribute('data-ready')) return;
    root.setAttribute('data-ready', '1');
    var base = root.getAttribute('data-base');
    /* Build stamp, so a rebuilt site never mixes new frames with an old
       cached mosaic.json (or the reverse). */
    var ver = '?v=' + (root.getAttribute('data-v') || '');
    var img = root.querySelector('.mw-img'), fade = root.querySelector('.mw-fade');
    var prev = root.querySelector('.mw-prev'), next = root.querySelector('.mw-next');
    var count = root.querySelector('.mw-count');
    var caps = root.querySelectorAll('.mw-captions section');
    var still = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
    var cells = root.querySelectorAll('.mw-table td[data-r]');
    var cols = root.querySelectorAll('.mw-table col');
    var tabs = root.querySelectorAll('.mw-views button');
    var cur = 0, view = VIEW[0], playing = 0, cache = {}, shade = null;
    fetch(base + 'mosaic.json' + ver).then(function (r) { return r.json(); }).then(function (j) {
      shade = j;
      for (var c = 0; c < cols.length && c + 1 < j.cols.length; c++)
        cols[c].style.width = ((j.cols[c + 1] - j.cols[c]) * 100).toFixed(2) + '%';
      root.classList.add('is-aligned');
      table();
    }).catch(function () {});

    function theme() { return document.body.classList.contains('light-mode') ? 'light' : 'dark'; }
    function url(name) { return base + theme() + '/' + name + '.webp' + ver; }
    function frame(k, f) { return 't' + k + '-' + (f < 10 ? '0' : '') + f; }
    function load(name) {
      var u = url(name);
      if (!cache[u]) { cache[u] = new Image(); cache[u].src = u; }
      return cache[u];
    }
    function preload() {
      for (var s = 0; s < STAGES; s++) load('s' + s);
      for (var f = 1; f <= FRAMES; f++) load(frame(MOVE, f));
    }

    function table() {
      var resid = view === 'res', pal = shade && shade[theme()];
      root.className = root.className.replace(/\bstep-\d\b/, 'step-' + cur)
        .replace(/\bview-\w+\b/, 'view-' + view);
      for (var t = 0; t < tabs.length; t++)
        tabs[t].setAttribute('aria-selected', String(tabs[t].getAttribute('data-view') === view));
      for (var i = 0; i < cells.length; i++) {
        var td = cells[i];
        if (!td.getAttribute('data-o')) td.setAttribute('data-o', td.textContent);
        var r = +td.getAttribute('data-r');
        if (!resid) {
          td.textContent = td.getAttribute(view === 'exp' ? 'data-e' : 'data-o');
          td.style.backgroundColor = td.style.color = td.style.outline = '';
          continue;
        }
        td.textContent = (r > 0 ? '+' : r < 0 ? '\u2212' : '') + Math.abs(r).toFixed(2);
        if (!pal) continue;
        var idx = +td.getAttribute('data-i');
        /* Outlined like the tile: darker blue, or dashed darker red. */
        if (pal.line) {
          td.style.outline = '1.5px ' + (pal.dash[idx] ? 'dashed' : 'solid') + ' ' + pal.line[idx];
          td.style.outlineOffset = '-3px';   /* onto the edge of the colour, inside the 1.5px border */
        }
        var hex = pal.fill[idx], c = [1, 3, 5].map(function (k) { return parseInt(hex.substr(k, 2), 16); });
        td.style.backgroundColor = 'rgba(' + c.join(',') + ',' + pal.alpha + ')';
        /* Light text on dark fills, as the plot's labels do. */
        var lum = (0.299 * c[0] + 0.587 * c[1] + 0.114 * c[2]) / 255;
        td.style.color = theme() === 'light' && lum < 0.5 ? '#fff' : '';
      }
    }

    function crossfade(name) {
      fade.src = url(name);
      fade.classList.remove('is-on');
      void fade.offsetWidth;
      fade.classList.add('is-on');
      setTimeout(function () { img.src = fade.src; fade.classList.remove('is-on'); }, still.matches ? 0 : 260);
    }

    function play(k, forward, done) {
      var id = ++playing, f = 0;
      var names = [];
      for (var i = 1; i <= FRAMES; i++) names.push(frame(k, i));
      if (!forward) names.reverse();
      names.forEach(load);
      var t0 = null;
      requestAnimationFrame(function step(ts) {
        if (id !== playing) return;
        if (t0 === null) t0 = ts;
        var n = Math.min(names.length, Math.floor((ts - t0) / FRAME_MS) + 1);
        if (n !== f) { f = n; img.src = url(names[f - 1]); }
        if (f < names.length) requestAnimationFrame(step); else done();
      });
    }

    /* Hover labels ------------------------------------------------------- */
    var figure = root.querySelector('.mw-figure');
    var tip = document.createElement('div'), hls = [];
    tip.className = 'mw-tip';
    tip.setAttribute('role', 'status');
    figure.appendChild(tip);
    /* Outline these boxes ([left, top, right, bottom] fractions) on the plot. */
    function outline(boxes) {
      for (var k = 0; k < Math.max(boxes.length, hls.length); k++) {
        if (!hls[k]) { hls[k] = document.createElement('div'); hls[k].className = 'mw-hl'; figure.appendChild(hls[k]); }
        var b = boxes[k], st = hls[k].style;
        if (!b) { st.display = 'none'; continue; }
        st.left = b[0] * 100 + '%'; st.top = b[1] * 100 + '%';
        st.width = (b[2] - b[0]) * 100 + '%'; st.height = (b[3] - b[1]) * 100 + '%';
        st.display = 'block';
      }
    }
    var hairNames = [].slice.call(root.querySelectorAll('.mw-table thead tr:last-child th'), 1, 5)
      .map(function (th) { return th.textContent; });
    var hairTotals = root.querySelectorAll('.mw-table tfoot .ht');
    var busyUntil = 0, hovered = null;

    function cell(h, e) { return root.querySelector('.mw-table td[data-i="' + (h * 4 + e) + '"]'); }
    function clearHover() {
      hovered = null; hoveredCell = null;
      tip.style.display = 'none';
      outline([]);
      var on = root.querySelectorAll('.mw-table .is-hover');
      for (var k = 0; k < on.length; k++) on[k].classList.remove('is-hover');
    }
    function hover(ev) {
      if (!shade || !shade.tiles || performance.now() < busyUntil) return clearHover();
      var box = figure.getBoundingClientRect();
      var fx = (ev.clientX - box.left) / box.width, fy = (ev.clientY - box.top) / box.height;
      var tiles = shade.tiles[cur], hit = null;
      for (var k = 0; k < tiles.length; k++) {
        var t = tiles[k];
        if (fx >= t[0] && fx <= t[2] && fy >= t[1] && fy <= t[3]) { hit = t; break; }
      }
      if (!hit) return clearHover();
      if (hit !== hovered) {
        clearHover();
        hovered = hit;
        var h = hit[4], e = hit[5], hair = hairNames[h];
        if (e < 0) {
          tip.textContent = hair + ' hair';
          hairTotals[h].classList.add('is-hover');
        } else {
          var td = cell(h, e);
          tip.textContent = hair + ' hair, ' + td.parentNode.querySelector('th').textContent.toLowerCase() + ' eyes';
          td.classList.add('is-hover');
        }
        outline([hit]);
        tip.style.display = 'block';
      }
      /* Beside the pointer, flipped to stay inside the figure. */
      var x = ev.clientX - box.left, y = ev.clientY - box.top;
      var tw = tip.offsetWidth, th = tip.offsetHeight;
      tip.style.left = (x + 14 + tw > box.width ? Math.max(0, x - 14 - tw) : x + 14) + 'px';
      tip.style.top = (y + 14 + th > box.height ? Math.max(0, y - 14 - th) : y + 14) + 'px';
    }
    figure.addEventListener('pointermove', function (ev) { if (ev.pointerType === 'mouse') hover(ev); });
    figure.addEventListener('pointerleave', function (ev) { if (ev.pointerType === 'mouse') clearHover(); });
    figure.addEventListener('pointerdown', function (ev) { if (ev.pointerType !== 'mouse') hover(ev); });

    /* From the table: outline the cell and its tile, no label. */
    var tableEl = root.querySelector('.mw-table'), hoveredCell = null;
    function tableHover(ev) {
      var td = ev.target.closest && ev.target.closest('td');
      if (!td || !shade || !shade.tiles || performance.now() < busyUntil) return clearHover();
      if (td === hoveredCell) return;
      var tiles = shade.tiles[cur], i = td.getAttribute('data-i'), boxes = [], k, t;
      function union(keep) {
        var u = null;
        for (k = 0; k < tiles.length; k++) {
          t = tiles[k];
          if (keep(t)) u = u ? [Math.min(u[0], t[0]), Math.min(u[1], t[1]), Math.max(u[2], t[2]), Math.max(u[3], t[3])] : t.slice(0, 4);
        }
        return u ? [u] : [];
      }
      if (i !== null) {                                   /* a count: its tile */
        var h = Math.floor(+i / 4), e = +i % 4;
        boxes = union(function (t) { return t[4] === h && (t[5] < 0 || t[5] === e); });
      } else if (td.classList.contains('n')) {            /* overall total: whole plot */
        boxes = union(function () { return true; });
      } else if (td.classList.contains('ht')) {           /* hair total: its column */
        var hh = [].indexOf.call(hairTotals, td);
        boxes = union(function (t) { return t[4] === hh; });
      } else if (td.classList.contains('et')) {           /* eye total: every tile of that eye colour */
        var row = td.parentNode, eyeCell = row.querySelector('td[data-i]');
        var ee = eyeCell ? +eyeCell.getAttribute('data-i') % 4 : -1;
        for (k = 0; k < tiles.length; k++) if (tiles[k][5] === ee) boxes.push(tiles[k]);
      }
      if (!boxes.length) return clearHover();
      clearHover();
      hoveredCell = td;
      td.classList.add('is-hover');
      outline(boxes);
    }
    tableEl.addEventListener('pointermove', function (ev) { if (ev.pointerType === 'mouse') tableHover(ev); });
    tableEl.addEventListener('pointerleave', function (ev) { if (ev.pointerType === 'mouse') clearHover(); });
    tableEl.addEventListener('pointerdown', function (ev) { if (ev.pointerType !== 'mouse') tableHover(ev); });

    document.addEventListener('pointerdown', function (ev) {
      if (ev.pointerType !== 'mouse' && !figure.contains(ev.target) && !tableEl.contains(ev.target)) clearHover();
    });

    function show(s) {
      clearHover();
      busyUntil = performance.now() + (still.matches ? 300 : FRAMES * FRAME_MS + 400);
      var from = cur;
      cur = s;
      prev.disabled = s === 0;
      next.disabled = s === STAGES - 1;
      count.textContent = 'Step ' + (s + 1) + ' of ' + STAGES;
      for (var i = 0; i < caps.length; i++) caps[i].hidden = i !== s;
      img.alt = caps[s].getAttribute('data-alt') || '';
      view = VIEW[s];
      table();
      var lo = Math.min(from, s);
      if (still.matches || Math.abs(s - from) !== 1) {
        playing++;
        crossfade('s' + s);
      } else if (lo === MOVE) {
        play(MOVE, s > from, function () { crossfade('s' + s); });
      } else if (from === MOVE + 1 && s === MOVE + 2) {
        /* expected -> observed, then shade */
        play(MOVE, false, function () { crossfade('s' + s); });
      } else if (from === MOVE + 2 && s === MOVE + 1) {
        /* unshade, then observed -> expected */
        playing++;
        img.src = url('s' + MOVE);
        play(MOVE, true, function () { crossfade('s' + s); });
      } else {
        playing++;
        crossfade('s' + s);
      }
    }

    for (var t = 0; t < tabs.length; t++)
      tabs[t].addEventListener('click', function () { view = this.getAttribute('data-view'); clearHover(); table(); });
    prev.addEventListener('click', function () { if (cur > 0) show(cur - 1); });
    next.addEventListener('click', function () { if (cur < STAGES - 1) show(cur + 1); });
    root.addEventListener('keydown', function (e) {
      if (e.target.tagName === 'INPUT') return;
      if (e.key === 'ArrowRight' && cur < STAGES - 1) { show(cur + 1); e.preventDefault(); }
      if (e.key === 'ArrowLeft' && cur > 0) { show(cur - 1); e.preventDefault(); }
    });
    /* Swap to the other theme's frames when light/dark changes. */
    new MutationObserver(function () {
      playing++;
      img.src = fade.src = url('s' + cur);
      table();
      preload();
    }).observe(document.body, { attributes: true, attributeFilter: ['class'] });

    /* Mark the sticky Back/Next row while it is pinned to the window's
       bottom edge rather than sitting in place. */
    var nav = root.querySelector('.mw-nav');
    function pinned() {
      if (!root.isConnected) {
        window.removeEventListener('scroll', pinned);
        window.removeEventListener('resize', pinned);
        return;
      }
      var r = nav.getBoundingClientRect(), h = window.innerHeight;
      var natural = nav.nextElementSibling.getBoundingClientRect().top;
      nav.classList.toggle('is-stuck', r.bottom >= h - 1 && natural > h + 1);
    }
    window.addEventListener('scroll', pinned, { passive: true });
    window.addEventListener('resize', pinned);
    pinned();

    for (var i = 0; i < caps.length; i++) caps[i].hidden = i !== 0;
    img.alt = caps[0].getAttribute('data-alt') || '';
    img.src = fade.src = url('s0');
    table();
    preload();
  }

  var root = document.getElementById('mosaic-walk');
  if (root) init(root);
})();
