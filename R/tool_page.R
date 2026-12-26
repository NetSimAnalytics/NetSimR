##############
#The page of a tool: its frame and its Welcome tab
##############

# A middle dot between the items of a line
netsimr_dot <- paste0(" ", intToUtf8(183), " ")

# The page of a tool: `...` are its tabs. `by` goes under its name in the bar and `title` in the browser's
# tab; `colours` are the bar's, the accent's, and the two of the busy indicator. `theme_key` keeps the choice of
# light or dark, `styles` names its style sheets, `head` goes in the page's head and `scripts` after it. The tables of inputs
# of a tool with `paste` take columns copied from a spreadsheet.
#
# (Built when the app starts, not when the package is installed: the theme compiles from where bslib is on
# the machine running it.)
netsimr_tool_page <- function(..., id, name, by, title, icon_name, colours, theme_key, styles, head = NULL, scripts = NULL, paste = FALSE,
                              code = FALSE, amount_inputs = TRUE) {
  bslib::page_navbar(
    lang = "en",
    title = div(
      class = "sim-brand",
      div(class = "sim-brand-mark", icon(icon_name)),
      div(
        class = "sim-brand-text",
        tags$span(class = "sim-brand-title", name),
        tags$span(class = "sim-brand-subtitle", paste0(by, " by NetSimR"))
      )
    ),
    window_title = paste0(name, " \u2013 ", title),
    id = id,
    selected = "welcome",
    fillable = FALSE,
    navbar_options = bslib::navbar_options(bg = colours[["bar"]], theme = "dark", underline = FALSE),
    theme = netsimr_bs_theme(colours[["accent"]], code = code),
    header = tagList(
      netsimr_tool_head(theme_key, netsimr_css(styles), head, if (paste) netsimr_paste_script(), code = code, amount_inputs = amount_inputs),
      # (these tell the server which theme is showing, so the charts are drawn in matching colours)
      netsimr_busy_indicators(colours[["busy_dark"]], colours[["busy"]]),
      scripts
    ),
    ...,
    bslib::nav_spacer(),
    bslib::nav_item(netsimr_theme_switch())
  )
}

# The Welcome tab of a tool: what it does (`text`), a button to its first tab (`start`: the tab, an icon and the
# button's text), a button that loads an example (its text, if any), how it works (`steps`, texts named by their
# titles), what it covers (`covers`, three lists of an icon, a title and the items) and the card about the package.
netsimr_welcome_panel <- function(name, title, text, start, example = NULL, steps, covers, about, note) {
  button <- tags$button(type = "button", class = "btn btn-light",
                        onclick = paste0("document.querySelector('.navbar a[data-value=\"", start[1], "\"]').click();"),
                        icon(start[2]), paste0(" ", start[3]))
  bslib::nav_panel(
    title = "Welcome",
    value = "welcome",
    icon = icon("house"),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(8, 4)),
      div(
        class = "sim-hero",
        div(class = "sim-hero-eyebrow", name),
        div(class = "sim-hero-title", title),
        p(class = "sim-hero-text", as.list(text)),
        if (is.null(example)) button else {
          div(class = "d-flex flex-wrap gap-2", button,
              actionButton("try_example", example, icon = icon("wand-magic-sparkles"), class = "btn btn-outline-light"))
        }
      ),
      bslib::card(
        netsimr_card_header("route", "How it works"),
        bslib::card_body(tags$ol(class = "sim-steps", lapply(names(steps), function(step) {
          tags$li(div(div(class = "sim-step-title", step), div(class = "sim-step-text", steps[[step]])))
        })))
      )
    ),
    do.call(bslib::layout_columns, c(list(col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4))), lapply(covers, function(x) {
      div(class = "sim-stat", div(class = "sim-stat-label", icon(x[[1]]), x[[2]]), div(class = "sim-stat-value", paste(x[[3]], collapse = netsimr_dot)))
    }))),
    netsimr_about_card(about, note)
  )
}
