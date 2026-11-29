/* The interactive charts of NetSimR's reports. Each .ichart element holds its chart as JSON
   (written by netsimr_report_ichart() in R/report_page.R), which this script draws as SVG in the
   colours of the page's theme, with the values under the pointer. The report stays one file
   that loads nothing from elsewhere. */
(function () {
  var NS = 'http://www.w3.org/2000/svg';
  var DASH = '6 4';
  var EM_DASH = '\u2014';

  function svgEl(name, attrs, parent, style) {
    var e = document.createElementNS(NS, name);
    for (var k in attrs) if (Object.prototype.hasOwnProperty.call(attrs, k)) e.setAttribute(k, attrs[k]);
    if (style) e.setAttribute('style', style);
    if (parent) parent.appendChild(e);
    return e;
  }

  function htmlEl(name, cls, parent, text) {
    var e = document.createElement(name);
    if (cls) e.className = cls;
    if (text !== undefined) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }

  /* a colour of the chart palette, which each theme sets (--c-blue, --c-navy, --c-red, --c-grey) */
  function colour(name) { return 'var(--c-' + (name || 'blue') + ')'; }

  function isNum(v) { return typeof v === 'number' && isFinite(v); }

  function fmtNumber(x, digits) {
    if (x === null || x === undefined || (typeof x === 'number' && isNaN(x))) return EM_DASH;
    if (!isFinite(x)) return x > 0 ? 'Inf' : '-Inf';
    if (Math.abs(x) >= 1e15) return x.toExponential(3);
    var out = (x + 0).toLocaleString('en-GB', { minimumFractionDigits: digits, maximumFractionDigits: digits });
    return out === '-0' ? '0' : out;
  }

  function fmtPct(p, digits) { return fmtNumber(100 * p, digits) + '%'; }

  /* a value in the chart's format: an amount, a share, a count or a return period */
  function fmtValue(v, f, digits) {
    f = f || {};
    if (v === null || v === undefined) return 'Inf';
    if (f.type === 'pct') return fmtPct(v, f.digits === undefined ? 1 : f.digits);
    if (f.type === 'count') return fmtNumber(v, 0);
    if (f.type === 'rp') {
      var d = Math.max(1, Math.ceil(Math.log(v) / Math.LN10) - 2);
      return '1 in ' + (v < 10 ? fmtNumber(v, 1) : fmtNumber(Math.round(v), 0)) + ' (' + fmtPct(1 - 1 / v, d) + ')';
    }
    return fmtNumber(v, digits === undefined ? (f.digits || 0) : digits);
  }

  /* the index of the value in increasing `xs` nearest `v` */
  function nearest(xs, v) {
    var lo = 0, hi = xs.length - 1;
    if (hi < 0) return -1;
    while (hi - lo > 1) {
      var mid = (lo + hi) >> 1;
      if (xs[mid] < v) lo = mid; else hi = mid;
    }
    return Math.abs(xs[lo] - v) <= Math.abs(xs[hi] - v) ? lo : hi;
  }

  /* the index of the last value in increasing `xs` at or below `v` (a step's level at v) */
  function stepIndex(xs, v) {
    var lo = 0, hi = xs.length - 1, found = 0;
    while (lo <= hi) {
      var mid = (lo + hi) >> 1;
      if (xs[mid] <= v) { found = mid; lo = mid + 1; } else hi = mid - 1;
    }
    return found;
  }

  function swatch(parent, item) {
    var sw = htmlEl('span', 'ichart-swatch', parent);
    if (item.bar) {
      sw.className += ' ichart-swatch-bar';
      sw.style.background = colour(item.color);
    } else {
      sw.style.borderTopColor = colour(item.color);
      if (item.dash) sw.style.borderTopStyle = 'dashed';
    }
    return sw;
  }

  function legend(box, spec) {
    var items = [];
    var series = spec.series || [];
    for (var i = 0; i < series.length; i++) if (!series[i].nokey) items.push(series[i]);
    var vlines = spec.vlines || [];
    for (var j = 0; j < vlines.length; j++) items.push(vlines[j]);
    if (!items.length) return;
    var lg = htmlEl('div', 'ichart-legend', box);
    for (var k = 0; k < items.length; k++) {
      var key = htmlEl('span', 'ichart-key', lg);
      swatch(key, items[k]);
      htmlEl('span', null, key, items[k].name);
    }
  }

  var clipCount = 0;

  function draw(box) {
    var spec = box.ichartSpec, plot = box.ichartPlot;
    var W = Math.round(plot.clientWidth);
    if (!W || W === box.ichartWidth) return;
    box.ichartWidth = W;
    while (plot.firstChild) plot.removeChild(plot.firstChild);

    /* taller on wide screens, so a chart across a wide page is not flat, up to 1.3 times its height */
    var base = spec.height || 360;
    var H = Math.round(Math.min(base * 1.3, Math.max(base, W * 0.3)));
    var svg = svgEl('svg', { viewBox: '0 0 ' + W + ' ' + H, width: '100%', 'aria-hidden': 'true', focusable: 'false' },
                    plot, 'display:block;height:auto');
    var hasAxes = isNum(spec.xmin) && isNum(spec.xmax) && isNum(spec.ymin) && isNum(spec.ymax);
    if (!hasAxes) {
      svgEl('text', { x: W / 2, y: H / 2, 'text-anchor': 'middle' }, svg, 'fill:var(--r-muted);font-size:13px')
        .textContent = spec.message || 'Nothing to draw.';
      return;
    }

    var xt = spec.xticks || { at: [], labels: [] };
    var yt = spec.yticks || { at: [], labels: [] };
    var widest = 0;
    for (var i = 0; i < yt.labels.length; i++) widest = Math.max(widest, String(yt.labels[i]).length);
    var L = Math.round(34 + widest * 6.6), R = 16, T = 10, B = 46;
    var pw = Math.max(20, W - L - R), ph = Math.max(20, H - T - B);
    var lx0 = spec.xlog ? Math.log(spec.xmin) : spec.xmin, lx1 = spec.xlog ? Math.log(spec.xmax) : spec.xmax;
    if (lx1 === lx0) lx1 = lx0 + 1;
    var y0 = spec.ymin, y1 = spec.ymax === spec.ymin ? spec.ymin + 1 : spec.ymax;
    function sx(v) { return L + ((spec.xlog ? Math.log(v) : v) - lx0) / (lx1 - lx0) * pw; }
    function sy(v) { return T + ph - (v - y0) / (y1 - y0) * ph; }
    function ix(px) { var t = lx0 + (px - L) / (pw) * (lx1 - lx0); return spec.xlog ? Math.exp(t) : t; }
    var inX = function (v) { return isNum(v) && v >= spec.xmin - 1e-9 * Math.abs(spec.xmax - spec.xmin) && v <= spec.xmax + 1e-9 * Math.abs(spec.xmax - spec.xmin); };

    var clipId = 'ichart-clip-' + (++clipCount);
    var defs = svgEl('defs', {}, svg);
    var clip = svgEl('clipPath', { id: clipId }, defs);
    svgEl('rect', { x: L - 2, y: T - 2, width: pw + 4, height: ph + 4 }, clip);

    /* grid and axes */
    var grid = 'stroke:var(--r-border);stroke-width:1';
    var tick = 'fill:var(--r-muted);font-size:11.5px';
    for (i = 0; i < yt.at.length; i++) {
      if (yt.at[i] < y0 || yt.at[i] > y1) continue;
      var gy = sy(yt.at[i]);
      svgEl('line', { x1: L, x2: L + pw, y1: gy, y2: gy }, svg, grid);
      svgEl('text', { x: L - 8, y: gy + 4, 'text-anchor': 'end' }, svg, tick).textContent = yt.labels[i];
    }
    var lastRight = -Infinity;
    for (i = 0; i < xt.at.length; i++) {
      if (!inX(xt.at[i])) continue;
      var gx = sx(xt.at[i]);
      if (spec.xgrid) svgEl('line', { x1: gx, x2: gx, y1: T, y2: T + ph }, svg, grid);
      var label = String(xt.labels[i]);
      var half = label.length * 3.3;
      /* kept inside the chart at both ends, and left out where it would overlap the one before */
      var tx = Math.max(half + 2, Math.min(W - half - 2, gx));
      if (tx - half < lastRight + 8) continue;
      lastRight = tx + half;
      svgEl('text', { x: tx, y: T + ph + 18, 'text-anchor': 'middle' }, svg, tick).textContent = label;
    }
    svgEl('line', { x1: L, x2: L + pw, y1: T + ph, y2: T + ph }, svg, 'stroke:var(--r-muted);stroke-width:1;opacity:0.5');
    var title = 'fill:var(--r-label);font-size:12.5px;font-weight:600';
    if (spec.xlabel) svgEl('text', { x: L + pw / 2, y: H - 6, 'text-anchor': 'middle' }, svg, title).textContent = spec.xlabel;
    if (spec.ylabel) {
      svgEl('text', { x: 0, y: 0, 'text-anchor': 'middle', transform: 'translate(14,' + (T + ph / 2) + ') rotate(-90)' }, svg, title)
        .textContent = spec.ylabel;
    }

    var layer = svgEl('g', { 'clip-path': 'url(#' + clipId + ')' }, svg);

    /* bars */
    var bars = spec.bars, rects = [], centres = [];
    if (bars) {
      for (i = 0; i < bars.y.length; i++) {
        var xa = sx(bars.x0[i]), xb = sx(bars.x1[i]);
        var gap = Math.min(1, (xb - xa) * 0.2);
        var top = sy(bars.y[i]), base = sy(Math.max(0, y0));
        rects.push(svgEl('rect', { x: xa + gap / 2, y: Math.min(top, base), width: Math.max(0.5, xb - xa - gap),
                                   height: Math.abs(base - top) }, layer, 'fill:' + colour(bars.color)));
        centres.push((xa + xb) / 2);
      }
    }

    /* vertical markers (the mean, VaR 99.5%, 1 in 200) */
    var vlines = spec.vlines || [];
    for (i = 0; i < vlines.length; i++) {
      if (!inX(vlines[i].x)) continue;
      var vx = sx(vlines[i].x);
      svgEl('line', { x1: vx, x2: vx, y1: T, y2: T + ph }, layer,
            'stroke:' + colour(vlines[i].color) + ';stroke-width:' + (vlines[i].width || 1.6) + (vlines[i].dash ? ';stroke-dasharray:' + DASH : ''));
    }

    /* lines, the first series drawn last so it is on top */
    var series = spec.series || [], pxs = [];
    for (var s = series.length - 1; s >= 0; s--) {
      var se = series[s], xs = se.x || spec.x, ys = se.y, d = '', pen = false, row = [];
      for (i = 0; i < ys.length; i++) {
        var px = isNum(xs[i]) ? sx(xs[i]) : NaN;
        row.push(px);
        if (!isNum(ys[i]) || !isNum(px)) { pen = false; continue; }
        var py = sy(ys[i]);
        if (!pen) d += 'M' + px.toFixed(1) + ' ' + py.toFixed(1);
        else if (se.step) d += 'H' + px.toFixed(1) + 'V' + py.toFixed(1);
        else d += 'L' + px.toFixed(1) + ' ' + py.toFixed(1);
        pen = true;
      }
      pxs[s] = row;
      if (d) {
        svgEl('path', { d: d }, layer, 'fill:none;stroke:' + colour(se.color) + ';stroke-width:' + (se.width || 2.2) +
              ';stroke-linejoin:round' + (se.dash ? ';stroke-dasharray:' + DASH : ''));
      }
    }

    if (spec.message) {
      svgEl('text', { x: L + pw / 2, y: T + ph / 2, 'text-anchor': 'middle' }, svg, 'fill:var(--r-muted);font-size:13px')
        .textContent = spec.message;
    }

    /* the values under the pointer */
    var cross = svgEl('line', { x1: 0, x2: 0, y1: T, y2: T + ph }, svg,
                      'stroke:var(--r-muted);stroke-width:1;stroke-dasharray:3 3;visibility:hidden;pointer-events:none');
    var dots = svgEl('g', {}, svg, 'pointer-events:none');
    var tip = htmlEl('div', 'ichart-tip', plot);
    var hit = svgEl('rect', { x: L, y: T, width: pw, height: ph }, svg, 'fill:transparent;cursor:crosshair');
    var lit = -1;

    function hide() {
      tip.style.display = 'none';
      cross.style.visibility = 'hidden';
      while (dots.firstChild) dots.removeChild(dots.firstChild);
      if (lit >= 0 && rects[lit]) rects[lit].style.opacity = '';
      lit = -1;
    }

    function addRow(parent, item, name, value) {
      var r = htmlEl('div', 'ichart-tip-row', parent);
      if (item) swatch(r, item);
      htmlEl('span', 'ichart-tip-name', r, name);
      htmlEl('span', 'ichart-tip-value', r, value);
    }

    function show(ev) {
      var box2 = svg.getBoundingClientRect();
      if (!box2.width) return;
      var k = W / box2.width;
      var px = Math.min(L + pw, Math.max(L, (ev.clientX - box2.left) * k));
      while (dots.firstChild) dots.removeChild(dots.firstChild);
      tip.textContent = '';
      var head = htmlEl('div', 'ichart-tip-head', tip);
      var at = px;

      if (bars && centres.length) {
        var b = nearest(centres, px);
        if (lit >= 0 && rects[lit]) rects[lit].style.opacity = '';
        lit = b;
        rects[b].style.opacity = '0.65';
        at = centres[b];
        head.textContent = bars.labels ? bars.labels[b] :
          fmtValue(bars.x0[b], spec.xfmt) + ' to ' + fmtValue(bars.x1[b], spec.xfmt);
        var share = bars.total ? ' (' + fmtPct(bars.y[b] / bars.total, bars.y[b] / bars.total < 0.01 && bars.y[b] > 0 ? 2 : 1) + ')' : '';
        addRow(tip, null, spec.yname || 'Simulations', fmtValue(bars.y[b], spec.yfmt) + share);
        cross.style.visibility = 'hidden';
      } else if (series.length) {
        var headSet = false;
        for (var s2 = 0; s2 < series.length; s2++) {
          var se2 = series[s2], xs2 = se2.x || spec.x, row2 = pxs[s2];
          var idx = se2.step ? stepIndex(row2, px) : nearest(row2, px);
          if (idx < 0) continue;
          if (!headSet) {
            var xv = se2.step ? ix(px) : xs2[idx];
            if (!se2.step) at = row2[idx];
            head.textContent = (spec.xname ? spec.xname + ' ' : '') + fmtValue(xv, spec.xfmt);
            headSet = true;
          }
          var yv = se2.y[idx];
          addRow(tip, se2, series.length === 1 && spec.yname ? spec.yname : se2.name,
                 fmtValue(isNum(yv) ? yv : null, spec.yfmt, se2.digits));
          if (isNum(yv)) {
            svgEl('circle', { cx: se2.step ? px : row2[idx], cy: sy(yv), r: 4 }, dots,
                  'fill:' + colour(se2.color) + ';stroke:var(--r-card-bg);stroke-width:2');
          }
        }
        cross.setAttribute('x1', at);
        cross.setAttribute('x2', at);
        cross.style.visibility = 'visible';
      }

      tip.style.display = 'block';
      var cx = at / k, width = tip.offsetWidth, room = plot.clientWidth;
      var left = cx + 14;
      if (left + width > room) left = cx - 14 - width;
      tip.style.left = Math.max(0, left) + 'px';
      tip.style.top = Math.max(0, (T + 8) / k) + 'px';
    }

    hit.addEventListener('pointermove', show);
    hit.addEventListener('pointerdown', show);
    hit.addEventListener('pointerleave', hide);
  }

  function setup() {
    var boxes = document.querySelectorAll('.ichart');
    for (var i = 0; i < boxes.length; i++) {
      var box = boxes[i];
      if (box.ichartSpec) continue;
      var data = box.querySelector('script[type="application/json"]');
      var spec;
      try { spec = JSON.parse(data ? data.textContent : '{}'); } catch (e) { spec = { message: 'The chart could not be read.' }; }
      box.ichartSpec = spec;
      legend(box, spec);
      box.ichartPlot = htmlEl('div', 'ichart-plot', box);
      draw(box);
      if (window.ResizeObserver) {
        (function (b) { new ResizeObserver(function () { draw(b); }).observe(b.ichartPlot); })(box);
      }
    }
  }

  window.addEventListener('resize', function () {
    var boxes = document.querySelectorAll('.ichart');
    for (var i = 0; i < boxes.length; i++) if (boxes[i].ichartSpec) draw(boxes[i]);
  });

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', setup);
  else setup();
})();
