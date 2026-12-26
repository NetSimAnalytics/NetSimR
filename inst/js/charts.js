/* The interactive charts of NetSimR's reports and tools. Each chart is JSON (its spec, described
   in R/report_charts.R), which this script draws as SVG in the colours of the page's theme, with
   the values under the pointer. A legend entry highlights the layers it names under the pointer,
   and a click hides or shows them; dragging across the plot zooms in, and a double click (or the
   Reset zoom button) zooms out. In a report each .ichart element holds its spec, and the report
   stays one file that loads nothing from elsewhere; in a tool, a Shiny output
   (netsimr_chart_output(), R/chart_output.R) receives it from the server. */
(function () {
  'use strict';

  var NS = 'http://www.w3.org/2000/svg';
  var EM_DASH = '\u2014';
  var MIDDLE_DOT = '\u00b7';
  var NEAR = 10;

  /* ---------- small helpers ---------- */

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
    if (text !== undefined && text !== null) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }

  function isNum(v) { return typeof v === 'number' && isFinite(v); }

  function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); }

  /* the theme the charts draw in: light when printing, otherwise the page's (data-theme in a
     report, data-bs-theme in a tool) */
  var printing = false;
  var THEME_ATTRIBUTES = ['data-theme', 'data-bs-theme'];
  function darkTheme() {
    if (printing) return false;
    for (var i = 0; i < THEME_ATTRIBUTES.length; i++) {
      var theme = document.documentElement.getAttribute(THEME_ATTRIBUTES[i]);
      if (theme) return theme === 'dark';
    }
    return !!(window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches);
  }

  /* a colour of the spec: "#rrggbb", or {l, d}, its light and dark theme colours */
  function colour(c, dark) {
    if (!c) return 'none';
    if (typeof c === 'string') return c;
    return dark ? c.d : c.l;
  }

  /* ---------- formatting ---------- */

  function fmtNumber(x, digits) {
    if (x === null || x === undefined || (typeof x === 'number' && isNaN(x))) return EM_DASH;
    if (!isFinite(x)) return x > 0 ? 'Inf' : '-Inf';
    if (Math.abs(x) >= 1e15) return x.toExponential(3);
    var out = (x + 0).toLocaleString('en-GB', { minimumFractionDigits: digits, maximumFractionDigits: digits });
    return out === '-0' ? '0' : out;
  }

  /* as many digits as a value needs: whole numbers from 1,000, otherwise five significant ones */
  function fmtAuto(x) {
    if (!isNum(x)) return fmtNumber(x, 0);
    if (Math.abs(x) >= 1000) return fmtNumber(x, 0);
    if (x === 0) return '0';
    return (x + 0).toLocaleString('en-GB', { maximumSignificantDigits: 5 });
  }

  /* a share, with more decimals than given for one that they would show as zero */
  function fmtPct(p, digits) {
    var size = Math.abs(100 * p);
    if (size > 0 && size < Math.pow(10, -digits)) digits = Math.min(6, Math.ceil(-Math.log(size) / Math.LN10) + 1);
    return fmtNumber(100 * p, digits) + '%';
  }

  /* ---------- the ticks of a zoomed axis (the spec's are R's, for the whole range) ---------- */

  /* the decimals a tick needs: those of the step between ticks (0.25 needs two) */
  function decimalsOf(x) {
    var s = String(+Math.abs(x).toPrecision(6));
    if (s.indexOf('e') >= 0) return Math.min(10, Math.max(0, Math.ceil(-Math.log(Math.abs(x)) / Math.LN10)));
    var dot = s.indexOf('.');
    return dot < 0 ? 0 : s.length - dot - 1;
  }

  /* a tick's label in the axis's format: a share, a return period or a number */
  function tickLabel(v, f, step) {
    f = f || {};
    if (f.type === 'pct') return fmtNumber(100 * v, decimalsOf(100 * step)) + '%';
    if (f.type === 'rp') return '1 in ' + fmtNumber(v, decimalsOf(step));
    return fmtNumber(v, decimalsOf(step));
  }

  /* about n ticks from lo to hi, at steps of 1, 2, 2.5 or 5 times a power of ten, or on a
     log axis at the powers of ten (with 2 and 5 times each when there are fewer than three) */
  function autoTicks(lo, hi, log, f, n) {
    var at = [], labels = [], i, v;
    if (log && lo > 0) {
      var p0 = Math.floor(Math.log(lo) / Math.LN10), p1 = Math.ceil(Math.log(hi) / Math.LN10);
      var mult = p1 - p0 < 3 ? [1, 2, 5] : [1];
      for (i = p0; i <= p1; i++) {
        for (var m = 0; m < mult.length; m++) {
          v = mult[m] * Math.pow(10, i);
          if (v >= lo * (1 - 1e-9) && v <= hi * (1 + 1e-9)) { at.push(v); labels.push(tickLabel(v, f, v)); }
        }
      }
      if (at.length >= 2) return { at: at, labels: labels };
      at = [];
      labels = [];
    }
    var raw = (hi - lo) / n, power = Math.pow(10, Math.floor(Math.log(raw) / Math.LN10)), r = raw / power;
    var step = (r <= 1 ? 1 : r <= 2 ? 2 : r <= 2.5 ? 2.5 : r <= 5 ? 5 : 10) * power;
    for (v = Math.ceil(lo / step - 1e-9) * step; v <= hi + step * 1e-9; v += step) {
      var t = Math.abs(v) < step * 1e-9 ? 0 : +v.toPrecision(12);
      at.push(t);
      labels.push(tickLabel(t, f, step));
    }
    return { at: at, labels: labels };
  }

  /* a value in a format of the spec: an amount, a share, a count, a return period or a number */
  function fmtValue(v, f, digits) {
    f = f || {};
    if (v === null || v === undefined) return EM_DASH;
    if (f.type === 'pct') return fmtPct(v, f.digits === undefined ? 1 : f.digits);
    if (f.type === 'count') return fmtNumber(v, 0);
    if (f.type === 'rp') {
      var d = Math.max(1, Math.ceil(Math.log(v) / Math.LN10) - 2);
      return '1 in ' + (v < 10 ? fmtNumber(v, 1) : fmtNumber(Math.round(v), 0)) + ' (' + fmtPct(1 - 1 / v, d) + ')';
    }
    if (f.type === 'amount') return fmtNumber(v, digits === undefined || digits === null ? (f.digits || 0) : digits);
    if (digits !== undefined && digits !== null) return fmtNumber(v, digits);
    return fmtAuto(v);
  }

  /* ---------- searching ---------- */

  /* the index of the value in increasing `xs` nearest `v` (NaN values are skipped) */
  function nearest(xs, v) {
    var best = -1, gap = Infinity;
    var lo = 0, hi = xs.length - 1;
    while (hi - lo > 1) {
      var mid = (lo + hi) >> 1;
      if (xs[mid] < v) lo = mid; else hi = mid;
    }
    for (var i = Math.max(0, lo - 2); i <= Math.min(xs.length - 1, hi + 2); i++) {
      if (isNum(xs[i]) && Math.abs(xs[i] - v) < gap) { gap = Math.abs(xs[i] - v); best = i; }
    }
    if (best < 0) {
      for (var j = 0; j < xs.length; j++) if (isNum(xs[j]) && Math.abs(xs[j] - v) < gap) { gap = Math.abs(xs[j] - v); best = j; }
    }
    return best;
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

  /* ---------- marks ---------- */

  function dashOf(d) { return d ? ';stroke-dasharray:' + d : ''; }

  /* a marker of a shape ("dot", "ring", "up", "down") at (x, y) */
  function marker(parent, shape, x, y, r, fill, strokeWidth) {
    if (shape === 'up' || shape === 'down') {
      var h = r * 1.15, s = shape === 'up' ? -1 : 1;
      return svgEl('path', { d: 'M' + (x - h) + ' ' + (y - s * h * 0.6) + 'L' + (x + h) + ' ' + (y - s * h * 0.6) +
                                'L' + x + ' ' + (y + s * h * 1.1) + 'Z' }, parent,
                   'fill:none;stroke:' + fill + ';stroke-width:' + (strokeWidth || 1.5));
    }
    if (shape === 'ring') {
      return svgEl('circle', { cx: x, cy: y, r: r }, parent, 'fill:none;stroke:' + fill + ';stroke-width:' + (strokeWidth || 1.5));
    }
    return svgEl('circle', { cx: x, cy: y, r: r }, parent, 'fill:' + fill);
  }

  /* the key of a legend entry or tooltip row: a line, a bar, a marker or a line with a dot */
  function swatch(parent, type, c, dash, shape) {
    var box = htmlEl('span', 'ichart-swatch', parent);
    var svg = svgEl('svg', { width: 20, height: 12, viewBox: '0 0 20 12', 'aria-hidden': 'true' }, box);
    if (type === 'bar' || type === 'rects') {
      svgEl('rect', { x: 4, y: 0.5, width: 12, height: 11, rx: 2 }, svg, 'fill:' + c);
    } else if (type === 'marker' || type === 'points') {
      marker(svg, shape || 'dot', 10, 6, 4, c, 1.6);
    } else {
      svgEl('line', { x1: 0, x2: 20, y1: 6, y2: 6 }, svg, 'stroke:' + c + ';stroke-width:2.5' + dashOf(dash));
      if (type === 'point') svgEl('circle', { cx: 10, cy: 6, r: 3.2 }, svg, 'fill:' + c);
    }
    return box;
  }

  /* ---------- drawing ---------- */

  /* the legend entry a layer belongs to: its key, or its name */
  function keyOf(layer) { return layer.key || layer.name || ''; }

  var clipCount = 0;

  function draw(box, force) {
    var spec = box.ichartSpec, plot = box.ichartPlot;
    var W = Math.round(plot.clientWidth);
    if (!W) return;
    var dark = darkTheme();
    if (!force && W === box.ichartWidth && dark === box.ichartDark) return;
    box.ichartWidth = W;
    box.ichartDark = dark;
    /* the legend entry with the keyboard's focus keeps it, and no other element loses its own */
    var active = document.activeElement;
    var focused = active && box.ichartLegend.contains(active) ? active.ichartName : null;
    clear(plot);
    clear(box.ichartLegend);

    /* the legend, above the plot; an entry that names layers (keyOf()) is a button that hides
       or shows them, and highlights them under the pointer */
    var legend = spec.legend || [];
    var layers = spec.layers || [];
    /* (without the names every object has, such as "constructor", which a level may be called) */
    var hidden = box.ichartHidden || (box.ichartHidden = Object.create(null));
    var named = Object.create(null), keys = [];
    for (var ki = 0; ki < layers.length; ki++) named[keyOf(layers[ki])] = true;
    for (var li = 0; li < legend.length; li++) {
      var key = htmlEl('span', 'ichart-key', box.ichartLegend), entry = legend[li].name;
      swatch(key, legend[li].type, colour(legend[li].color, dark), legend[li].dash, legend[li].shape);
      htmlEl('span', null, key, entry);
      if (!entry || !named[entry]) continue;
      key.className = 'ichart-key ichart-key-toggle' + (hidden[entry] ? ' ichart-key-off' : '');
      key.setAttribute('role', 'button');
      key.setAttribute('tabindex', '0');
      key.setAttribute('aria-pressed', hidden[entry] ? 'false' : 'true');
      key.title = (hidden[entry] ? 'Show ' : 'Hide ') + entry;
      keys.push({ el: key, name: entry });
      key.ichartName = entry;
      if (focused === entry) key.focus();
    }

    /* taller on wide screens, so a chart across a wide page is not flat, up to 1.3 times its height */
    var base = spec.height || 360;
    var H = Math.round(Math.min(base * 1.3, Math.max(base, W * 0.3)));
    /* exactly H pixels high: from its width, a plot a fraction of a pixel wider than W would
       be a fraction of a pixel taller than H, and a card that scrolls would show a scrollbar
       for it, narrowing the plot and redrawing it, again and again */
    var svg = svgEl('svg', { viewBox: '0 0 ' + W + ' ' + H, width: '100%', 'aria-hidden': 'true', focusable: 'false' },
                    plot, 'display:block;height:' + H + 'px');
    var hasAxes = isNum(spec.xmin) && isNum(spec.xmax) && isNum(spec.ymin) && isNum(spec.ymax);
    if (!hasAxes) {
      svgEl('text', { x: W / 2, y: H / 2, 'text-anchor': 'middle' }, svg, 'fill:var(--r-muted);font-size:13px')
        .textContent = spec.message || 'Nothing to draw.';
      return;
    }
    /* the range shown: the spec's, or the part of it zoomed into; at the end of the legend's row,
       how to zoom, or the button that zooms out */
    var zoom = box.ichartZoom || null;
    if (zoom) {
      var reset = htmlEl('button', 'ichart-reset', box.ichartLegend, 'Reset zoom');
      reset.type = 'button';
      reset.addEventListener('click', function () { box.ichartZoom = null; draw(box, true); });
    } else {
      htmlEl('span', 'ichart-hint', box.ichartLegend, 'Drag to zoom');
    }
    var vx0 = zoom ? zoom.x0 : spec.xmin, vx1 = zoom ? zoom.x1 : spec.xmax;
    var vy0 = zoom ? zoom.y0 : spec.ymin, vy1 = zoom ? zoom.y1 : spec.ymax;

    /* margins from the widest tick labels and the category labels */
    var xt = spec.xticks || { at: [], labels: [] };
    var yt = spec.yticks || { at: [], labels: [] };
    var y2t = spec.y2ticks || null;
    var cats = spec.xcats || null;
    if (zoom) {
      if (!cats) xt = autoTicks(vx0, vx1, spec.xlog, spec.xfmt, Math.max(3, Math.round(W / 130)));
      yt = autoTicks(vy0, vy1, false, spec.yfmt, Math.max(3, Math.round(H / 70)));
    }
    var charW = 6.6;
    function widest(labels) {
      var w = 0;
      for (var i = 0; i < labels.length; i++) w = Math.max(w, String(labels[i]).length);
      return w;
    }
    var L = Math.round(34 + widest(yt.labels) * charW);
    var R = y2t ? Math.round(40 + widest(y2t.labels) * charW) : 16;
    var T = 10, B = 46;
    var pw = Math.max(20, W - L - R);
    var slanted = false, every = 1;
    if (cats && cats.length) {
      var slot = pw / cats.length, catW = widest(cats) * charW;
      if (catW + 6 > slot) {
        slanted = true;
        every = Math.max(1, Math.ceil(16 / slot));
        B = Math.min(Math.round(catW * 0.72 + 34), Math.round(H * 0.4));
      }
    }
    var ph = Math.max(20, H - T - B);
    var lx0 = spec.xlog ? Math.log(vx0) : vx0, lx1 = spec.xlog ? Math.log(vx1) : vx1;
    if (lx1 === lx0) lx1 = lx0 + 1;
    var y0 = vy0, y1 = vy1 === vy0 ? vy0 + 1 : vy1;
    function sx(v) { return L + ((spec.xlog ? Math.log(v) : v) - lx0) / (lx1 - lx0) * pw; }
    function sy(v) { return T + ph - (v - y0) / (y1 - y0) * ph; }
    function ix(px) { var t = lx0 + (px - L) / pw * (lx1 - lx0); return spec.xlog ? Math.exp(t) : t; }
    function iy(py) { return y0 + (T + ph - py) / ph * (y1 - y0); }
    var tol = 1e-9 * Math.abs(vx1 - vx0);
    function inX(v) { return isNum(v) && v >= vx0 - tol && v <= vx1 + tol; }
    function inY(v) { return isNum(v) && v >= y0 - 1e-9 * (y1 - y0) && v <= y1 + 1e-9 * (y1 - y0); }

    var clipId = 'ichart-clip-' + (++clipCount);
    var clip = svgEl('clipPath', { id: clipId }, svgEl('defs', {}, svg));
    svgEl('rect', { x: L, y: T - 1, width: pw, height: ph + 2 }, clip);

    /* grid and axes */
    var grid = 'stroke:var(--r-border);stroke-width:1';
    var tick = 'fill:var(--r-muted);font-size:11.5px';
    var i;
    for (i = 0; i < yt.at.length; i++) {
      if (!inY(yt.at[i])) continue;
      var gy = sy(yt.at[i]);
      svgEl('line', { x1: L, x2: L + pw, y1: gy, y2: gy }, svg, grid);
      svgEl('text', { x: L - 8, y: gy + 4, 'text-anchor': 'end' }, svg, tick).textContent = yt.labels[i];
    }
    if (y2t) {
      for (i = 0; i < y2t.at.length; i++) {
        if (!inY(y2t.at[i])) continue;
        svgEl('text', { x: L + pw + 8, y: sy(y2t.at[i]) + 4, 'text-anchor': 'start' }, svg, tick).textContent = y2t.labels[i];
      }
    }
    if (cats) {
      for (i = 0; i < cats.length; i += every) {
        if (!inX(i + 1)) continue;
        var cx = sx(i + 1), label = String(cats[i]);
        if (slanted) {
          svgEl('text', { x: cx, y: T + ph + 14, 'text-anchor': 'end', transform: 'rotate(-40 ' + cx + ' ' + (T + ph + 14) + ')' },
                svg, tick).textContent = label;
        } else {
          svgEl('text', { x: cx, y: T + ph + 18, 'text-anchor': 'middle' }, svg, tick).textContent = label;
        }
      }
    } else {
      var lastRight = -Infinity;
      for (i = 0; i < xt.at.length; i++) {
        if (!inX(xt.at[i])) continue;
        var gx = sx(xt.at[i]), text = String(xt.labels[i]);
        if (spec.xgrid) svgEl('line', { x1: gx, x2: gx, y1: T, y2: T + ph }, svg, grid);
        var half = text.length * 3.3;
        /* kept inside the chart at both ends, and left out where it would overlap the one before */
        var tx = Math.max(half + 2, Math.min(W - half - 2, gx));
        if (tx - half < lastRight + 8) continue;
        lastRight = tx + half;
        svgEl('text', { x: tx, y: T + ph + 18, 'text-anchor': 'middle' }, svg, tick).textContent = text;
      }
    }
    svgEl('line', { x1: L, x2: L + pw, y1: T + ph, y2: T + ph }, svg, 'stroke:var(--r-muted);stroke-width:1;opacity:0.5');
    var title = 'fill:var(--r-label);font-size:12.5px;font-weight:600';
    if (spec.xlabel) {
      /* a long title on a narrow chart is smaller, and kept inside it */
      var size = Math.max(9, Math.min(12.5, (W - 8) / (0.56 * spec.xlabel.length)));
      var halfTitle = Math.min(W / 2, 0.28 * size * spec.xlabel.length);
      svgEl('text', { x: Math.max(halfTitle, Math.min(W - halfTitle, L + pw / 2)), y: H - 6, 'text-anchor': 'middle' }, svg,
            'fill:var(--r-label);font-size:' + size.toFixed(1) + 'px;font-weight:600').textContent = spec.xlabel;
    }
    if (spec.ylabel) {
      svgEl('text', { x: 0, y: 0, 'text-anchor': 'middle', transform: 'translate(14,' + (T + ph / 2) + ') rotate(-90)' }, svg, title)
        .textContent = spec.ylabel;
    }
    if (y2t && spec.y2label) {
      svgEl('text', { x: 0, y: 0, 'text-anchor': 'middle', transform: 'translate(' + (W - 15) + ',' + (T + ph / 2) + ') rotate(90)' },
            svg, 'fill:var(--r-muted);font-size:12.5px;font-weight:600').textContent = spec.y2label;
    }

    /* the layers, in order; markers are not clipped, so those at the edge show whole */
    var clippedAll = svgEl('g', { 'clip-path': 'url(#' + clipId + ')' }, svg);
    var freeAll = svgEl('g', {}, svg);
    var drawn = [];
    for (var n = 0; n < layers.length; n++) {
      var layer = layers[n], c = colour(layer.color, dark), d = { layer: layer, key: keyOf(layer) };
      if (d.key && hidden[d.key]) continue;
      /* each layer in groups of its own, which the legend highlights */
      var clipped = svgEl('g', {}, clippedAll), free = svgEl('g', {}, freeAll);
      d.groups = [clipped, free];
      if (layer.type === 'line') {
        var path = '', pen = false, xs = [];
        for (i = 0; i < layer.y.length; i++) {
          var px = isNum(layer.x[i]) && (!spec.xlog || layer.x[i] > 0) ? sx(layer.x[i]) : NaN;
          xs.push(px);
          if (!isNum(layer.y[i]) || !isNum(px)) { pen = false; continue; }
          var py = sy(layer.y[i]);
          if (!pen) path += 'M' + px.toFixed(1) + ' ' + py.toFixed(1);
          else if (layer.step) path += 'H' + px.toFixed(1) + 'V' + py.toFixed(1);
          else path += 'L' + px.toFixed(1) + ' ' + py.toFixed(1);
          pen = true;
        }
        if (path) {
          svgEl('path', { d: path }, clipped, 'fill:none;stroke:' + c + ';stroke-width:' + (layer.width || 2) +
                ';stroke-linejoin:round' + dashOf(layer.dash));
        }
        if (layer.markers) {
          for (i = 0; i < layer.y.length; i++) {
            if (isNum(xs[i]) && inX(layer.x[i]) && inY(layer.y[i])) {
              marker(free, 'dot', xs[i], sy(layer.y[i]), 3.6 * (layer.msize || 0.95), c);
            }
          }
        }
        d.px = xs;
      } else if (layer.type === 'points') {
        d.pts = [];
        for (i = 0; i < layer.x.length; i++) {
          if (!inX(layer.x[i]) || !inY(layer.y[i])) continue;
          var mx = sx(layer.x[i]), my = sy(layer.y[i]);
          marker(free, layer.shape, mx, my, 3.6 * (layer.size || 0.85), c);
          d.pts.push({ i: i, x: mx, y: my });
        }
      } else if (layer.type === 'rects') {
        d.rects = [];
        var stroke = colour(layer.border, dark);
        for (i = 0; i < layer.x0.length; i++) {
          /* (a bar outside the part zoomed into would leave a line at its edge) */
          if (!isNum(layer.y0[i]) || !isNum(layer.y1[i]) || layer.x1[i] <= vx0 || layer.x0[i] >= vx1) { d.rects.push(null); continue; }
          var xa = sx(Math.max(layer.x0[i], vx0)), xb = sx(Math.min(layer.x1[i], vx1));
          var ya = sy(Math.min(Math.max(layer.y0[i], y0), y1)), yb = sy(Math.min(Math.max(layer.y1[i], y0), y1));
          /* a border separates bars while they are wide enough */
          var bordered = layer.border && (!layer.border_auto || xb - xa > 6);
          d.rects.push(svgEl('rect', { x: xa, y: Math.min(ya, yb), width: Math.max(0.5, xb - xa), height: Math.abs(ya - yb) }, clipped,
                             'fill:' + c + (bordered ? ';stroke:' + stroke + ';stroke-width:1' : '')));
        }
      } else if (layer.type === 'hline' || layer.type === 'vline') {
        var style = 'stroke:' + c + ';stroke-width:' + (layer.width || 1.2) + dashOf(layer.dash);
        for (i = 0; i < layer.at.length; i++) {
          var at = layer.at[i];
          if (layer.type === 'hline' && inY(at)) svgEl('line', { x1: L, x2: L + pw, y1: sy(at), y2: sy(at) }, clipped, style);
          if (layer.type === 'vline' && inX(at)) svgEl('line', { x1: sx(at), x2: sx(at), y1: T, y2: T + ph }, clipped, style);
        }
      }
      drawn.push(d);
    }

    if (spec.message) {
      svgEl('text', { x: L + pw / 2, y: T + ph / 2, 'text-anchor': 'middle' }, svg, 'fill:var(--r-muted);font-size:13px')
        .textContent = spec.message;
    }

    /* ---------- the values under the pointer ---------- */

    var cross = svgEl('line', { x1: 0, x2: 0, y1: T, y2: T + ph }, svg,
                      'stroke:var(--r-muted);stroke-width:1;stroke-dasharray:3 3;visibility:hidden;pointer-events:none');
    var marks = svgEl('g', {}, svg, 'pointer-events:none');
    var tip = htmlEl('div', 'ichart-tip', plot);
    var hit = svgEl('rect', { x: L, y: T, width: pw, height: ph }, svg, 'fill:transparent;cursor:crosshair');
    var lit = [];
    var tipping = drawn.filter(function (dd) { return dd.layer.tip !== false; });

    function unlight() {
      for (var k = 0; k < lit.length; k++) lit[k].style.opacity = '';
      lit = [];
    }

    function hide() {
      tip.style.display = 'none';
      cross.style.visibility = 'hidden';
      clear(marks);
      unlight();
    }

    function row(type, layer, name, value) {
      var r = htmlEl('div', 'ichart-tip-row', tip);
      if (layer) swatch(r, type, colour(layer.color, dark), layer.dash, layer.shape);
      htmlEl('span', 'ichart-tip-name', r, name);
      return htmlEl('span', 'ichart-tip-value', r, value);
    }

    function xText(v) {
      if (cats) return cats[Math.min(cats.length, Math.max(1, Math.round(v))) - 1];
      return fmtValue(v, spec.xfmt);
    }

    /* the nearest marker within reach of the pointer, if any */
    function nearPoint(px, py) {
      var best = null, gap = NEAR;
      for (var k = 0; k < tipping.length; k++) {
        var pts = tipping[k].pts;
        if (!pts) continue;
        for (var m = 0; m < pts.length; m++) {
          var g = Math.sqrt((pts[m].x - px) * (pts[m].x - px) + (pts[m].y - py) * (pts[m].y - py));
          if (g < gap) { gap = g; best = { d: tipping[k], p: pts[m] }; }
        }
      }
      return best;
    }

    function showPoint(found) {
      var layer = found.d.layer, i0 = found.p.i;
      var label = layer.labels ? layer.labels[i0] : null;
      htmlEl('div', 'ichart-tip-head', tip, (label ? label + ' ' + MIDDLE_DOT + ' ' : '') + (layer.name || ''));
      row(null, null, spec.xname || spec.xlabel || 'x', xText(layer.x[i0]));
      row(null, null, spec.yname || spec.ylabel || 'y', fmtValue(layer.values ? layer.values[i0] : layer.y[i0], spec.yfmt));
      svgEl('circle', { cx: found.p.x, cy: found.p.y, r: 7 }, marks, 'fill:none;stroke:var(--r-text);stroke-width:1.5');
      cross.style.visibility = 'hidden';
      return found.p.x;
    }

    /* the anchor of the tooltip along the x axis: a category, a point of the first line, or the
       pointer itself (with the bin of a histogram under it as the heading) */
    function anchorAt(px) {
      var k, j;
      if (cats) {
        var idx = Math.min(cats.length, Math.max(1, Math.round(ix(px))));
        return { x: idx, px: sx(idx), head: cats[idx - 1] };
      }
      for (k = 0; k < tipping.length; k++) {
        if (!tipping[k].px || tipping[k].layer.step) continue;
        j = nearest(tipping[k].px, px);
        if (j >= 0) {
          var xv = tipping[k].layer.x[j];
          return { x: xv, px: tipping[k].px[j], head: (spec.xname ? spec.xname + ' ' : '') + fmtValue(xv, spec.xfmt) };
        }
      }
      var x = ix(px);
      for (k = 0; k < tipping.length; k++) {
        var lay = tipping[k].layer;
        if (lay.type !== 'rects') continue;
        for (j = 0; j < lay.x0.length; j++) {
          if (x >= lay.x0[j] && x <= lay.x1[j]) {
            return { x: x, px: px, bars: true,
                     head: lay.labels ? lay.labels[j] : fmtValue(lay.x0[j], spec.xfmt) + ' to ' + fmtValue(lay.x1[j], spec.xfmt) };
          }
        }
      }
      return { x: x, px: px, head: (spec.xname ? spec.xname + ' ' : '') + fmtValue(x, spec.xfmt) };
    }

    function showAlong(px) {
      var a = anchorAt(px), k, j;
      htmlEl('div', 'ichart-tip-head', tip, a.head);
      var seen = Object.create(null), rows = 0, lines = 0;
      var single = tipping.length === 1 && spec.yname;
      for (k = 0; k < tipping.length; k++) {
        var dd = tipping[k], layer = dd.layer, name = single ? spec.yname : (layer.name || '');
        if (layer.type === 'line') {
          j = -1;
          if (cats) {
            for (var m = 0; m < layer.x.length; m++) if (Math.abs(layer.x[m] - a.x) < 1e-9) { j = m; break; }
          } else {
            j = layer.step ? stepIndex(dd.px, a.px) : nearest(dd.px, a.px);
          }
          if (j < 0 || !isNum(layer.y[j])) continue;
          var valueText = fmtValue(layer.y[j], spec.yfmt, layer.digits);
          if (seen[name]) {
            /* two lines of one name are the ends of a band: both values, where both have one */
            if (Math.abs(dd.px[j] - a.px) < 1 && seen[name].textContent !== valueText) seen[name].textContent += ' to ' + valueText;
            continue;
          }
          seen[name] = row('line', layer, name, valueText);
          rows++;
          lines++;
          if (inY(layer.y[j])) {
            svgEl('circle', { cx: layer.step ? a.px : dd.px[j], cy: sy(layer.y[j]), r: 4 }, marks,
                  'fill:' + colour(layer.color, dark) + ';stroke:var(--r-card-bg);stroke-width:2');
          }
        } else if (layer.type === 'rects') {
          for (j = 0; j < layer.x0.length; j++) {
            if (!dd.rects[j] || a.x < layer.x0[j] || a.x > layer.x1[j]) continue;
            var value = layer.values ? layer.values[j] : layer.y1[j] - layer.y0[j];
            var share = layer.total ? ' (' + fmtPct(value / layer.total, value / layer.total < 0.01 && value > 0 ? 2 : 1) + ')' : '';
            row('rects', layer, name, fmtValue(value, layer.fmt || spec.yfmt) + share);
            rows++;
            dd.rects[j].style.opacity = '0.7';
            lit.push(dd.rects[j]);
            break;
          }
        } else if (layer.type === 'points' && cats) {
          /* a category's single marker; of a cloud, the marker under the pointer shows instead */
          var at = [];
          for (j = 0; j < layer.x.length; j++) if (Math.round(layer.x[j]) === a.x) at.push(j);
          if (at.length === 1) {
            row('points', layer, name, fmtValue(layer.values ? layer.values[at[0]] : layer.y[at[0]], spec.yfmt));
            rows++;
          }
        }
      }
      if (lines || (cats && rows)) {
        cross.setAttribute('x1', a.px);
        cross.setAttribute('x2', a.px);
        cross.style.visibility = 'visible';
      } else {
        cross.style.visibility = 'hidden';
      }
      return rows ? a.px : null;
    }

    function show(ev) {
      var rect = svg.getBoundingClientRect();
      if (!rect.width) return;
      var k = W / rect.width;
      var px = Math.min(L + pw, Math.max(L, (ev.clientX - rect.left) * k));
      var py = (ev.clientY - rect.top) * k;
      clear(marks);
      clear(tip);
      unlight();
      var found = nearPoint(px, py);
      var at = found ? showPoint(found) : showAlong(px);
      if (at === null) { hide(); return; }
      tip.style.display = 'block';
      var cx = at / k, width = tip.offsetWidth, room = plot.clientWidth;
      var left = cx + 14;
      if (left + width > room) left = cx - 14 - width;
      tip.style.left = Math.max(0, left) + 'px';
      tip.style.top = Math.max(0, (T + 8) / k) + 'px';
    }

    /* the legend: the layers of an entry stand out under the pointer, and a click (or Enter or
       Space) hides or shows them */
    function highlight(name) {
      for (var k = 0; k < drawn.length; k++) {
        var dim = name !== null && drawn[k].key !== name;
        drawn[k].groups[0].style.opacity = dim ? '0.15' : '';
        drawn[k].groups[1].style.opacity = dim ? '0.15' : '';
      }
    }
    keys.forEach(function (k) {
      function toggle() {
        if (hidden[k.name]) delete hidden[k.name]; else hidden[k.name] = true;
        draw(box, true);
      }
      k.el.addEventListener('mouseenter', function () { if (!hidden[k.name]) highlight(k.name); });
      k.el.addEventListener('mouseleave', function () { highlight(null); });
      k.el.addEventListener('click', toggle);
      k.el.addEventListener('keydown', function (ev) {
        if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); toggle(); }
      });
    });

    /* zooming: dragging with a mouse marks the part to show (across: the x axis, up or down:
       the y axis, or both); a double click or the button shows it all again */
    function zoomTo(z) {
      box.ichartZoom = z;
      draw(box, true);
    }
    var drag = null, band = null;
    function plotPoint(ev) {
      var rect = svg.getBoundingClientRect(), k = W / rect.width;
      return { x: Math.min(L + pw, Math.max(L, (ev.clientX - rect.left) * k)),
               y: Math.min(T + ph, Math.max(T, (ev.clientY - rect.top) * k)) };
    }
    hit.addEventListener('pointerdown', function (ev) {
      if (ev.pointerType === 'touch' || ev.button !== 0) { show(ev); return; }
      drag = plotPoint(ev);
      if (hit.setPointerCapture) hit.setPointerCapture(ev.pointerId);
      ev.preventDefault();
    });
    hit.addEventListener('pointermove', function (ev) {
      if (!drag) { show(ev); return; }
      var p = plotPoint(ev), wide = Math.abs(p.x - drag.x) >= 6, tall = Math.abs(p.y - drag.y) >= 6;
      if (!wide && !tall) return;
      hide();
      if (!band) band = svgEl('rect', {}, svg, 'fill:var(--r-muted);fill-opacity:0.15;stroke:var(--r-muted);stroke-width:1;pointer-events:none');
      band.setAttribute('x', wide ? Math.min(p.x, drag.x) : L);
      band.setAttribute('width', wide ? Math.abs(p.x - drag.x) : pw);
      band.setAttribute('y', tall ? Math.min(p.y, drag.y) : T);
      band.setAttribute('height', tall ? Math.abs(p.y - drag.y) : ph);
    });
    hit.addEventListener('pointerup', function (ev) {
      if (!drag) return;
      var p = plotPoint(ev), start = drag;
      drag = null;
      if (band) { band.parentNode.removeChild(band); band = null; }
      var wide = Math.abs(p.x - start.x) >= 6, tall = Math.abs(p.y - start.y) >= 6;
      if (!wide && !tall) { show(ev); return; }
      zoomTo({
        x0: wide ? ix(Math.min(p.x, start.x)) : vx0, x1: wide ? ix(Math.max(p.x, start.x)) : vx1,
        y0: tall ? iy(Math.max(p.y, start.y)) : vy0, y1: tall ? iy(Math.min(p.y, start.y)) : vy1
      });
    });
    hit.addEventListener('dblclick', function () { if (zoom) zoomTo(null); });
    hit.addEventListener('pointerleave', function () { if (!drag) hide(); });
  }

  /* ---------- setting up ---------- */

  function each(fn) {
    var boxes = document.querySelectorAll('.ichart');
    for (var i = 0; i < boxes.length; i++) if (boxes[i].ichartSpec) fn(boxes[i]);
  }

  function parse(json) {
    try { return JSON.parse(json || '{}'); } catch (e) { return { message: 'The chart could not be read.' }; }
  }

  /* draws the chart of `spec` in the .ichart element `box`, and again whenever its width changes */
  function mount(box, spec) {
    box.ichartSpec = spec;
    box.ichartLegend = htmlEl('div', 'ichart-legend', box);
    box.ichartPlot = htmlEl('div', 'ichart-plot', box);
    /* the plot is the image, with the chart's description; the legend beside it keeps its
       toggle buttons, which inside an element of role img a screen reader would not announce */
    var label = box.getAttribute('aria-label');
    box.setAttribute('role', 'group');
    if (label) {
      box.removeAttribute('aria-label');
      box.ichartPlot.setAttribute('role', 'img');
      box.ichartPlot.setAttribute('aria-label', label);
    }
    draw(box, true);
    if (window.ResizeObserver) {
      new ResizeObserver(function () { draw(box); }).observe(box.ichartPlot);
    }
  }

  /* the charts of a report, whose specs are in the page */
  function setup() {
    var boxes = document.querySelectorAll('.ichart');
    for (var i = 0; i < boxes.length; i++) {
      var box = boxes[i];
      if (box.ichartSpec) continue;
      var data = box.querySelector('script[type="application/json"]');
      mount(box, parse(data ? data.textContent : null));
    }
  }

  /* the charts of a tool: a Shiny output, whose value is the spec as JSON (or null for none) */
  if (window.Shiny && window.Shiny.OutputBinding && window.Shiny.outputBindings) {
    var binding = new window.Shiny.OutputBinding();
    binding.find = function (scope) {
      return window.jQuery(scope).find('.netsimr-chart');
    };
    /* the page sets the height of its charts (data-height), and the spec or the page says
       what the chart shows (alt) */
    binding.renderValue = function (el, json) {
      clear(el);
      if (json === null || json === undefined) return;
      var spec = parse(json);
      var height = Number(el.getAttribute('data-height'));
      if (height > 0) spec.height = height;
      var box = htmlEl('div', 'ichart', el);
      var alt = spec.alt || el.getAttribute('data-alt');
      if (alt) box.setAttribute('aria-label', alt);
      mount(box, spec);
    };
    window.Shiny.outputBindings.register(binding, 'netsimr.chart');
  }

  window.addEventListener('resize', function () { each(function (b) { draw(b); }); });

  /* the theme switch, or the app the report sits in, sets data-theme, and a tool's theme switch
     sets data-bs-theme: redraw in its colours */
  if (window.MutationObserver) {
    new MutationObserver(function () { each(function (b) { draw(b, true); }); })
      .observe(document.documentElement, { attributes: true, attributeFilter: THEME_ATTRIBUTES });
  }

  /* printing uses the light theme */
  function setPrinting(on) {
    if (printing === on) return;
    printing = on;
    each(function (b) { draw(b, true); });
  }
  window.addEventListener('beforeprint', function () { setPrinting(true); });
  window.addEventListener('afterprint', function () { setPrinting(false); });

  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', setup);
  else setup();
})();
