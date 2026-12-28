/* Pasting from a spreadsheet into the tools' tables of inputs (R/paste_grid.R).

   A table is a .netsimr-paste element whose inputs carry their place (data-paste-row and
   data-paste-col, from 0), what they hold (data-paste-kind: "amount", "ratio", "percent", "text"
   or "choice"), their column's name in the plural (data-paste-name) and their row's
   (data-paste-label). A block of cells pasted into an input fills the table from there, as in a
   spreadsheet; a block with the rows' names in its first column goes to the rows it names. All of
   a block is read before any of it is entered, so that a paste either works or changes nothing.
   Enter and the up and down arrows move along a column. */
(function () {
  'use strict';

  /* the rows and cells of a copied block: tabs between cells, quotes around a cell that holds a
     tab, a line break or a quote */
  function readBlock(text) {
    var rows = [], row = [], cell = '', quoted = false, i, ch;
    text = String(text).replace(/\r\n?/g, '\n').replace(/\n+$/, '');
    for (i = 0; i < text.length; i++) {
      ch = text.charAt(i);
      if (quoted) {
        if (ch !== '"') cell += ch;
        else if (text.charAt(i + 1) === '"') { cell += '"'; i++; }
        else quoted = false;
      } else if (ch === '"' && cell === '' && closes(text, i)) quoted = true;
      else if (ch === '\t') { row.push(cell); cell = ''; }
      else if (ch === '\n') { row.push(cell); rows.push(row); row = []; cell = ''; }
      else cell += ch;
    }
    row.push(cell);
    rows.push(row);
    var width = Math.max.apply(null, rows.map(function (r) { return r.length; }));
    return rows.map(function (r) {
      while (r.length < width) r.push('');
      return r.map(function (x) { return x.replace(/\s+/g, ' ').trim(); });
    });
  }
  /* whether the quote at i opens a quoted cell: one that a quote closes at the cell's end */
  function closes(text, i) {
    return /^"(?:[^"]|"")*"(?=[\t\n]|$)/.test(text.slice(i));
  }

  /* A number as a spreadsheet shows it: currency signs and codes, spaces, a percent sign, and
     brackets for a negative. `comma` is true where the comma is the decimal mark. null when it is
     not a number; `blank` for an empty cell or a lone dash. */
  function readNumber(text, comma) {
    var t = text.replace(/[\u2212\u2013\u2014]/g, '-').replace(/^[A-Z]{3}\s|\s[A-Z]{3}$/, '')
      .replace(/[$\u00a3\u20ac\u00a5\s'\u2019]/g, '');
    if (t === '' || t === '-') return { blank: true };
    var percent = /%$/.test(t);
    if (percent) t = t.slice(0, -1);
    var negative = /^\(.*\)$/.test(t);
    if (negative) t = t.slice(1, -1);
    if (comma) t = t.replace(/[.,]/g, function (mark) { return mark === ',' ? '.' : ','; });
    /* (0,653 is no thousand: its comma is a decimal one) */
    if (!/^[-+]?(\d+|[1-9]\d{0,2}(,\d{3})+)?(\.\d*)?(e[-+]?\d+)?$/i.test(t) || !/\d/.test(t)) return null;
    var value = Number(t.replace(/,/g, ''));
    if (!isFinite(value)) return null;
    return { value: negative ? -value : value, percent: percent };
  }

  /* the numbers of a column's cells: read with a decimal point, or with a decimal comma where only
     that reads all of them, or where the rest of the block (`comma`) can only be read so. A ratio (a
     factor, an index, a correlation) has no thousands, so a single comma in it is always a decimal one */
  function readNumbers(cells, kind, comma) {
    var read = function (comma) { return cells.map(function (x) { return readNumber(x, comma); }); };
    var all = function (values) { return values.every(function (v) { return v !== null; }); };
    var commas = kind !== 'amount' && cells.some(function (x) { return /,/.test(x); }) &&
      !cells.some(function (x) { return /\./.test(x); });
    if (comma && kind === 'amount') commas = true;
    var values = read(commas);
    if (!all(values)) {
      var other = read(!commas);
      if (all(other)) values = other;
    }
    return values;
  }

  /* whether a block writes decimals with a comma: a cell such as 1.234,56 or 1,02 can only be read so, and none only with a point */
  function decimalComma(texts) {
    var only = function (comma) { return texts.some(function (x) { return readNumber(x, comma) && !readNumber(x, !comma); }); };
    return only(true) && !only(false);
  }
  /* 1.020 is a thousand and twenty in much of Europe: the first such cell of a column of whole amounts, where nothing tells */
  function perhapsThousands(cells) {
    var whole = cells.every(function (x) { return x === '' || /^\d+$|^\d{1,3}(\.\d{3})+$/.test(x); });
    var found = whole ? cells.filter(function (x) { return /^[1-9]\d{0,2}\.\d{3}$/.test(x); }) : [];
    return found.length ? found[0] : null;
  }

  function choiceValue(select, text) {
    var wanted = text.toLowerCase();
    for (var i = 0; i < select.options.length; i++) {
      var option = select.options[i];
      if (option.value.toLowerCase() === wanted || option.text.trim().toLowerCase() === wanted) return option.value;
    }
    return null;
  }

  function plainNumber(text) { return /^[-+]?(\d+\.?\d*|\.\d+)(e[-+]?\d+)?$/i.test(text); }
  function isNumeric(kind) { return kind === 'amount' || kind === 'ratio' || kind === 'percent'; }
  function list(words) {
    return words.length < 2 ? words.join('') : words.slice(0, -1).join(', ') + ' and ' + words[words.length - 1];
  }

  /* the table's inputs by place, and the names of its rows and columns */
  function readGrid(grid) {
    var g = { at: {}, rows: 0, cols: 0, labels: [], names: [], kinds: [],
              one: grid.getAttribute('data-paste-one'), many: grid.getAttribute('data-paste-many') };
    Array.prototype.forEach.call(grid.querySelectorAll('[data-paste-row]'), function (el) {
      var r = Number(el.getAttribute('data-paste-row')), c = Number(el.getAttribute('data-paste-col'));
      g.at[r + ',' + c] = el;
      g.rows = Math.max(g.rows, r + 1);
      g.cols = Math.max(g.cols, c + 1);
      g.labels[r] = el.getAttribute('data-paste-label');
      g.names[c] = el.getAttribute('data-paste-name');
      g.kinds[c] = el.getAttribute('data-paste-kind');
    });
    return g;
  }

  function transpose(block) {
    return block[0].map(function (x, j) { return block.map(function (row) { return row[j]; }); });
  }

  /* where each cell of the block goes: { cells: [{ el, text, row, col }], notes }, or { error } */
  function place(block, g, row, col) {
    var notes = [], i, j;
    var labels = g.labels.map(function (x) { return String(x).toLowerCase(); });
    var place_of = function (text) { return labels.indexOf(text.toLowerCase()); };
    /* a row of values for a table that is read down its columns */
    if (block.length === 1 && block[0].length > g.cols - col && block[0].length > 2) block = transpose(block);
    /* a first row of headings, over at least one row of numbers */
    var hasNumber = function (cells) {
      return cells.some(function (x) { var n = readNumber(x) || readNumber(x, true); return n && !n.blank; });
    };
    var named = block.length > 1 && block[0].length > 1 && place_of(block[1][0]) >= 0;
    /* (without the rows' names, text in a block that fills the table exactly is a missing value, not
       a heading: dropping it would move every value up a row) */
    if (block.length > 1 && isNumeric(g.kinds[col]) && (named || row + block.length !== g.rows) &&
        block[0].some(function (x) { return x !== ''; }) && !hasNumber(block[0]) && hasNumber(block[1])) {
      block = block.slice(1);
      notes.push('The first row was taken as headings.');
    }
    /* the rows' names in the first column */
    var target = null;
    if (block[0].length > 1) {
      var found = block.map(function (r) { return place_of(r[0]); });
      var known = found.filter(function (r) { return r >= 0; });
      var distinct = known.every(function (r, k) { return known.indexOf(r) === k; });
      if (known.length > 0 && distinct && 2 * known.length >= block.length) {
        var outside = block.filter(function (r, k) { return found[k] < 0 && r[0] !== ''; }).map(function (r) { return r[0]; });
        if (outside.length) notes.push('Left out, as they are not in the table: ' + list(outside.slice(0, 5)) +
          (outside.length > 5 ? ' and ' + (outside.length - 5) + ' more' : '') + '.');
        block = block.filter(function (r, k) { return found[k] >= 0; }).map(function (r) { return r.slice(1); });
        target = known;
      }
    }
    if (target === null) {
      if (row + block.length > g.rows) {
        return { error: block.length > g.rows
          ? 'There are ' + block.length + ' rows to paste and ' + g.rows + ' ' + g.many + ' in the table.'
          : 'There are ' + block.length + ' rows to paste, and only ' + (g.rows - row) + ' ' + g.many + ' from ' + g.labels[row] +
            ' on. Paste them into the first box.' };
      }
      target = block.map(function (x, k) { return row + k; });
    }
    if (col + block[0].length > g.cols) {
      return { error: 'There are ' + block[0].length + ' columns to paste, and ' + (g.cols - col) + ' in the table from this one on.' };
    }
    var cells = [];
    for (i = 0; i < block.length; i++) for (j = 0; j < block[0].length; j++) {
      var el = g.at[target[i] + ',' + (col + j)];
      if (el) cells.push({ el: el, text: block[i][j], row: target[i], col: col + j });
    }
    return cells.length ? { cells: cells, notes: notes } : { error: 'None of these cells has a box in the table.' };
  }

  /* a whole correlation matrix, wherever it is pasted: its rows and columns are the table's. Only
     the cells above the diagonal have inputs, their columns named by the lines; one filled in below it only is turned over.
     A matrix headed by the lines' names is read by them, in whatever order they are */
  function placeMatrix(block, g) {
    var k = g.cols, top = null, side = null, notes = [];
    var lines = g.names.slice();
    lines[0] = g.labels[0];
    if (block.length === k + 1) {
      top = block[0].slice(block[0].length - k);
      block = block.slice(1);
    }
    if (block.length === k && block[0].length === k + 1) {
      side = block.map(function (r) { return r[0]; });
      block = block.map(function (r) { return r.slice(1); });
    }
    if (block.length !== k || block[0].length !== k) return null;
    /* the line of each heading: null when none is a line's name, false when only some are */
    var order = function (headings) {
      if (!headings) return null;
      var lower = lines.map(function (x) { return String(x).toLowerCase(); });
      var at = headings.map(function (x) { return lower.indexOf(x.toLowerCase()); });
      var known = at.filter(function (x) { return x >= 0; });
      if (!known.length) return null;
      return known.length === k && at.every(function (x, n) { return at.indexOf(x) === n; }) ? at : false;
    };
    var across = order(top), down = order(side);
    if (across === false || down === false) {
      return { error: 'The matrix is headed ' + list(across === false ? top : side) + ', and the lines are ' + list(lines) +
        '. Give them the same names, or copy the matrix without its headings.' };
    }
    if (across || down) {
      var sorted = lines.map(function () { return []; });
      block.forEach(function (r, m) { r.forEach(function (x, n) { sorted[(down || across)[m]][(across || down)[n]] = x; }); });
      block = sorted;
    } else if (top || side) notes.push('Its headings are not the names of the lines, so it was read in the order of the lines.');
    var cells = [];
    var share = function (n) { return n.percent ? n.value / 100 : n.value; };
    for (var i = 0; i < k; i++) for (var j = i + 1; j < k; j++) {
      var upper = block[i][j], lower = block[j][i];
      var a = readNumber(upper, /,/.test(upper)), b = readNumber(lower, /,/.test(lower));
      if (a && b && !a.blank && !b.blank && Math.abs(share(a) - share(b)) > 1e-9) {
        return { error: 'The matrix is not symmetric: ' + g.labels[i] + ' and ' + g.names[j] + ' have ' + upper + ' and ' + lower + '.' };
      }
      cells.push({ el: g.at[i + ',' + j], text: upper === '' ? lower : upper, row: i, col: j });
    }
    return { cells: cells, notes: notes };
  }

  /* the values of the placed cells, column by column: { values, notes } or { error } */
  function readCells(cells, g) {
    var notes = [], columns = {}, error = null;
    var comma = decimalComma(cells.filter(function (cell) { return isNumeric(g.kinds[cell.col]); }).map(function (cell) { return cell.text; }));
    cells.forEach(function (cell) { (columns[cell.col] = columns[cell.col] || []).push(cell); });
    Object.keys(columns).forEach(function (key) {
      var column = columns[key], kind = g.kinds[key];
      var bad = function (cell, what) {
        if (!error) error = g.labels[cell.row] + ' has "' + cell.text + '", which is not ' + what + '.';
      };
      if (kind === 'text') column.forEach(function (cell) { cell.value = cell.text; });
      else if (kind === 'choice') column.forEach(function (cell) {
        cell.value = cell.text === '' ? cell.el.value : choiceValue(cell.el, cell.text);
        if (cell.value === null) bad(cell, 'one of the ' + g.names[key]);
      });
      else {
        var texts = column.map(function (cell) { return cell.text; });
        var numbers = readNumbers(texts, kind, comma);
        var doubt = kind === 'amount' && !comma ? perhapsThousands(texts) : null;
        if (doubt && numbers.every(function (n) { return n !== null; })) notes.push(doubt + ' was read as ' + Number(doubt) + ', with a decimal point: if it is ' + doubt.replace('.', '') +
          ', copy the cells without the marks of the thousands.');
        var given = numbers.filter(function (n) { return n && !n.blank; });
        /* loss ratios as shares: Excel holds 70% as 0.7. A file's column has the same rule (rsv_percentages()) */
        var shares = kind === 'percent' && given.length > 0 && given.every(function (n) { return !n.percent && Math.abs(n.value) <= 5; }) &&
          given.some(function (n) { return n.value !== 0; });
        if (shares) notes.push('The ' + g.names[key] + ' were read as shares: ' + given[0].value + ' is ' +
          Number((100 * given[0].value).toPrecision(12)) + '%.');
        column.forEach(function (cell, i) {
          var n = numbers[i];
          if (n === null) { bad(cell, 'a number'); return; }
          if (n.blank) { cell.value = ''; return; }
          var scale = shares ? 100 : n.percent && kind !== 'percent' ? 0.01 : 1;
          cell.value = String(scale === 1 ? n.value : Number((n.value * scale).toPrecision(12)));
        });
      }
    });
    return error ? { error: error } : { notes: notes };
  }

  function enter(el, value) {
    el.value = value;
    window.jQuery(el).trigger('change');
  }

  /* the line over the table: what was pasted, with a button that takes it back, or why nothing was */
  function say(grid, text, failed, undo) {
    var note = grid.querySelector('.netsimr-paste-note');
    grid.netsimrUndo = undo || null;
    if (!note) return;
    note.textContent = text;
    note.classList.toggle('netsimr-paste-failed', !!failed);
    note.classList.toggle('netsimr-paste-done', !failed);
    if (undo) {
      var button = document.createElement('button');
      button.type = 'button';
      button.className = 'btn btn-link netsimr-paste-undo';
      button.textContent = 'Undo';
      note.appendChild(document.createTextNode(' '));
      note.appendChild(button);
    }
  }
  function undo(grid) {
    var before = grid.netsimrUndo;
    if (!before) return;
    before.forEach(function (cell) { if (document.contains(cell.el)) enter(cell.el, cell.value); });
    say(grid, 'The paste was undone.');
    before[0].el.focus();
  }

  function paste(grid, input, text) {
    var g = readGrid(grid), block = readBlock(text);
    var single = block.length === 1 && block[0].length === 1;
    var placed = grid.hasAttribute('data-paste-matrix') && !single ? placeMatrix(block, g) : null;
    if (!placed) placed = place(block, g, Number(input.getAttribute('data-paste-row')), Number(input.getAttribute('data-paste-col')));
    var read = placed.error ? placed : readCells(placed.cells, g);
    if (read.error) {
      say(grid, 'Nothing was pasted. ' + read.error, true);
      return;
    }
    var before = placed.cells.map(function (cell) { return { el: cell.el, value: cell.el.value }; });
    placed.cells.forEach(function (cell) { enter(cell.el, cell.value); });
    var rows = [], names = [];
    placed.cells.forEach(function (cell) {
      if (rows.indexOf(cell.row) < 0) rows.push(cell.row);
      if (names.indexOf(g.names[cell.col]) < 0) names.push(g.names[cell.col]);
    });
    rows.sort(function (a, b) { return a - b; });
    var what = grid.hasAttribute('data-paste-matrix')
      ? placed.cells.length + ' ' + (placed.cells.length === 1 ? 'correlation' : 'correlations') + '.'
      : list(names) + ' of ' + rows.length + ' ' + (rows.length === 1 ? g.one : g.many) + ', ' + g.labels[rows[0]] +
        (rows.length > 1 ? ' to ' + g.labels[rows[rows.length - 1]] : '') + '.';
    grid.netsimrTyped = false;
    say(grid, ['Pasted the ' + what].concat(placed.notes, read.notes).join(' '), false, before);
  }

  function cellOf(event) {
    var el = event.target;
    return el && el.getAttribute && el.getAttribute('data-paste-row') !== null ? el : null;
  }

  document.addEventListener('paste', function (event) {
    var input = cellOf(event), data = event.clipboardData || window.clipboardData;
    var grid = input && input.closest('.netsimr-paste');
    if (!grid || !data) return;
    var text = data.getData('text/plain') || data.getData('Text') || '';
    var block = readBlock(text), kind = input.getAttribute('data-paste-kind');
    if (text.trim() === '') return;
    /* one plain value goes in as the browser would put it, at the cursor */
    if (block.length === 1 && block[0].length === 1 && (!isNumeric(kind) || (plainNumber(block[0][0]) && kind !== 'percent'))) return;
    event.preventDefault();
    paste(grid, input, text);
  });

  document.addEventListener('click', function (event) {
    var button = event.target.closest && event.target.closest('.netsimr-paste-undo');
    if (button) undo(button.closest('.netsimr-paste'));
  });

  document.addEventListener('keydown', function (event) {
    var input = cellOf(event);
    if (!input || event.altKey) return;
    var grid = input.closest('.netsimr-paste');
    /* the browser's own undo knows nothing of a paste into many boxes */
    if ((event.ctrlKey || event.metaKey) && !event.shiftKey && event.key.toLowerCase() === 'z' && grid && grid.netsimrUndo && !grid.netsimrTyped) {
      event.preventDefault();
      undo(grid);
      return;
    }
    if (event.ctrlKey || event.metaKey || input.tagName === 'SELECT') return;
    var step = event.key === 'ArrowDown' || (event.key === 'Enter' && !event.shiftKey) ? 1
      : event.key === 'ArrowUp' || event.key === 'Enter' ? -1 : 0;
    if (!step || !grid) return;
    var next = grid.querySelector('[data-paste-row="' + (Number(input.getAttribute('data-paste-row')) + step) +
      '"][data-paste-col="' + input.getAttribute('data-paste-col') + '"]');
    /* (at the table's end, an arrow would change a number box's value) */
    if (next || event.key !== 'Enter') event.preventDefault();
    if (next) { next.focus(); if (next.select) next.select(); }
  });
  /* typing after a paste gives Ctrl+Z back to the browser; the Undo button stays */
  document.addEventListener('input', function (event) {
    var input = cellOf(event), grid = input && input.closest('.netsimr-paste');
    if (grid) grid.netsimrTyped = true;
  });
})();
