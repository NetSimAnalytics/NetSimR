#the scripts of the pages (inst/js and the amount inputs) run in node.js, where it is installed, with
#the few parts of a page they use: how they read numbers. The browser tests are in the test-app files

run_script <- function(lines) {
  node <- Sys.which("node")
  skip_on_cran()
  skip_if(!nzchar(node), "node.js is not installed")
  file <- tempfile(fileext = ".js")
  on.exit(unlink(file))
  writeLines(enc2utf8(lines), file, useBytes = TRUE)
  jsonlite::fromJSON(paste(system2(node, shQuote(file), stdout = TRUE), collapse = "\n"))
}

test_that("an amount field reads thousands separators, and not a decimal comma as one", {
  skip_if_not_installed("jsonlite")
  typed <- c("1,000,000", "1 000 000", "1'250", "0,653", "2,50", "-1,200.5", "0.653", "1e6", "50k", "", "0,000", "12,345",
             #a point before three digits that end in 0 marks thousands in much of Europe: asked for again
             "30.000", "-1.500", "1.245", "30.00", "1,030.000", "1030.000", "0.500")
  shown <- run_script(c(
    "var binding; var window = {}; var Shiny = { InputBinding: function () {}, inputBindings: { register: function (b) { binding = b; } } };",
    "window.Shiny = Shiny; var $ = { extend: Object.assign };", netsimr_amount_input_js,
    paste0("var typed = ", netsimr_json(typed), ";"),
    "console.log(JSON.stringify(typed.map(function (x) { var n = binding.getValue({ value: x }); return n === null ? 'none' : String(n); })));"))
  expect_identical(shown, c("1000000", "1000000", "1250", "none", "none", "-1200.5", "0.653", "1000000", "none", "none", "none", "12345",
                            "none", "none", "1.245", "30", "1030", "1030", "0.5"))
})

test_that("an amount field drawn again is not still marked as unread", {
  skip_if_not_installed("jsonlite")
  sent <- run_script(c(
    "var binding, sent = []; var Shiny = { InputBinding: function () {}, inputBindings: { register: function (b) { binding = b; } },",
    "  setInputValue: function (id, value) { sent.push(id + ' ' + value); } };",
    "var window = { Shiny: Shiny }, on = {}; var $ = function (el) { return { on: function (name, f) { on[name] = f; } }; }; $.extend = Object.assign;",
    netsimr_amount_input_js,
    "function field(text) { return { id: 'premium', value: text, classList: { toggle: function () {} }, setAttribute: function () {} }; }",
    "var typed = field(''); binding.initialize(typed); binding.subscribe(typed, function () {});",
    "typed.value = '50k'; on['change.simAmount']();",
    "binding.initialize(field('')); binding.initialize(field('')); console.log(JSON.stringify(sent));"))
  #(the premium of the simulator, drawn again empty, was still said not to be a number)
  expect_identical(sent, c("premium_unread true", "premium_unread false"))
})

test_that("a pasted column reads the comma of 0,653 as a decimal one", {
  skip_if_not_installed("jsonlite")
  page <- c(
    "var on = {}; var entered = [];",
    "var document = { addEventListener: function (name, f) { (on[name] = on[name] || []).push(f); }, contains: function () { return true; } };",
    "var window = { jQuery: function (el) { return { trigger: function () { entered.push(el.value); } }; } };",
    "function box(row, kind) { return { value: '', closest: function () { return grid; }, getAttribute: function (a) {",
    "  return { 'data-paste-row': String(row), 'data-paste-col': '0', 'data-paste-kind': kind, 'data-paste-name': 'premiums', 'data-paste-label': 'r' + row }[a] || null; } }; }",
    "var boxes = [], grid = { querySelectorAll: function () { return boxes; }, querySelector: function () { return null; },",
    "  getAttribute: function () { return 'rows'; }, hasAttribute: function () { return false; } };",
    netsimr_js("paste-grid"),
    "function pasted(text, kind) { entered = []; boxes = text.split('\\n').map(function (x, i) { return box(i, kind); });",
    "  on.paste[0]({ target: boxes[0], clipboardData: { getData: function () { return text; } }, preventDefault: function () {} }); return entered; }",
    "console.log(JSON.stringify([pasted('0,653\\n1,250\\n-2,500', 'amount'), pasted('1,653\\n1,250\\n(300)', 'amount'),",
    "  pasted('0,653\\n1,250\\n1,5', 'ratio'), pasted('$1,200\\n1,000.5\\n-', 'amount')]));")
  read <- run_script(page)
  #(the first was 653, 1250 and -2500)
  expect_identical(read[1, ], c("0.653", "1.25", "-2.5"))
  expect_identical(read[2, ], c("1653", "1250", "-300"))
  expect_identical(read[3, ], c("0.653", "1.25", "1.5"))
  expect_identical(read[4, ], c("1200", "1000.5", ""))
})

#the text of the tooltip of a chart (a netsimr_chart_model()) under the pointer at the pixel x of a plot 700 wide,
#drawn on a stand-in for the page that keeps the elements the script makes
chart_tooltip <- function(chart, x) {
  spec <- netsimr_chart_spec_of(function(dark) chart)
  text <- run_script(c(
    "function El(name) { this.name = name; this.children = []; this.attrs = {}; this.style = {}; this.on = {}; this.text = ''; this.clientWidth = 700; this.offsetWidth = 80; }",
    "El.prototype = {",
    "  setAttribute: function (k, v) { this.attrs[k] = String(v); }, getAttribute: function (k) { return k in this.attrs ? this.attrs[k] : null; },",
    "  removeAttribute: function (k) { delete this.attrs[k]; }, appendChild: function (c) { c.parentNode = this; this.children.push(c); return c; },",
    "  removeChild: function (c) { this.children = this.children.filter(function (x) { return x !== c; }); }, get firstChild() { return this.children[0] || null; },",
    "  set textContent(t) { this.text = String(t); this.children = []; }, get textContent() { return this.text + this.children.map(function (c) { return c.textContent; }).join('|'); },",
    "  addEventListener: function (n, f) { this.on[n] = f; }, contains: function () { return false; },",
    "  getBoundingClientRect: function () { return { left: 0, top: 0, width: 700, height: 380 }; }, querySelector: function () { return data; },",
    "  find: function (test) { return test(this) ? this : this.children.reduce(function (found, c) { return found || c.find(test); }, null); } };",
    paste0("var data = { textContent: JSON.stringify(", netsimr_json(spec), ") }, box = new El('div');"),
    "var window = { addEventListener: function () {} };",
    "var document = { createElement: function (n) { return new El(n); }, createElementNS: function (s, n) { return new El(n); }, documentElement: new El('html'),",
    "  querySelectorAll: function () { return [box]; }, addEventListener: function () {}, readyState: 'complete', activeElement: null };",
    netsimr_charts_js(),
    paste0("box.find(function (e) { return e.on.pointermove; }).on.pointermove({ clientX: ", x, ", clientY: 100 });"),
    "console.log(JSON.stringify([box.find(function (e) { return e.className === 'ichart-tip'; }).textContent]));"))
  text
}

test_that("a chart's tooltip has both ends of a band, shares too small for its decimals, and any name", {
  skip_if_not_installed("jsonlite")
  line <- function(name, y) list(name = name, x = 1:3, y = y, colour = "#111111")
  band <- netsimr_line_chart(list(line("Hill", c(2, 2, 2)), line("95% band", c(1, 1, 1)), line("95% band", c(3, 3.5, 4))), "Claims used", "Alpha")
  expect_match(chart_tooltip(band, 690), "95% band|1 to 4", fixed = TRUE)
  shares <- netsimr_line_chart(list(line("constructor", c(0.5, 0.01, 0.0002)), line("clerk", c(0.5, 0.01, 0.002))), "Year", "Share", y_percent = TRUE)
  text <- chart_tooltip(shares, 690)
  expect_match(text, "constructor|", fixed = TRUE)
  expect_match(text, "0.020%", fixed = TRUE)
  expect_match(text, "0.2%", fixed = TRUE)
})
