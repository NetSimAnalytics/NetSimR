# Exports the package's Shiny tools as shinylive apps, which run in the browser with
# webR: no R or server needed. Each app installs NetSimR from the website's WebAssembly
# repository (built by r-wasm/actions/build-rwasm in .github/workflows/pkgdown.yaml) and its
# dependencies from webR's, then starts its tool.
#
#   Rscript pkgdown/shinylive-apps.R <output directory> [<WebAssembly repository URL>]
#
# The output directory gets one folder per tool and the shared shinylive assets.
args <- commandArgs(TRUE)
out <- if (length(args) >= 1) args[1] else "docs/apps"
repo <- if (length(args) >= 2) args[2] else "https://netsimr.netsimanalytics.com/wasm"

tools <- c(
  simulator = "run_shiny_simulator",
  distribution = "run_shiny_distribution_fitting_tool",
  glm = "run_shiny_glm_fitting_tool",
  reserving = "run_shiny_reserving_tool",
  reinsurance = "run_shiny_reinsurance_pricing_tool",
  portfolio = "run_shiny_portfolio_tool",
  "rate-change" = "run_shiny_rate_change_tool",
  "claims-inflation" = "run_shiny_claims_inflation_tool",
  "data-check" = "run_shiny_data_check_tool"
)
titles <- c(
  simulator = "NetSimulator \u2013 Claims & Reinsurance Simulator",
  distribution = "NetDisFit \u2013 Distribution Fitting Tool",
  glm = "NetGLM \u2013 GLM Fitting Tool",
  reserving = "NetReserve \u2013 Claims Reserving Tool",
  reinsurance = "NetTreaty \u2013 Reinsurance Pricing Tool",
  portfolio = "NetCapital \u2013 Portfolio Capital Tool",
  "rate-change" = "NetRateChange \u2013 Rate Monitoring Tool",
  "claims-inflation" = "NetInflation \u2013 Claims Inflation Tool",
  "data-check" = "NetDataCheck \u2013 Data Check Tool"
)

# what a link to a tool shows when it is shared (LinkedIn, Teams, Slack, search results):
# a description and the tool's screenshot from pkgdown/assets/screenshots
descriptions <- c(
  simulator = paste("Simulate claims with Pareto tails, caps and reinsurance layers, with return periods",
                    "and a report. Free, in your browser: your data stays on your computer."),
  distribution = paste("Fit claim counts and sizes, with reporting thresholds and policy limits, and compare",
                       "the fits. Free, in your browser: your data stays on your computer."),
  glm = paste("Fit GLMs with splines, stepwise selection or the lasso, and download the rate table.",
              "Free, in your browser: your data stays on your computer."),
  reserving = paste("Chain ladder, Mack, Bornhuetter-Ferguson, bootstrap, IFRS 17 and Solvency II reserves.",
                    "Free, in your browser: your data stays on your computer."),
  reinsurance = paste("Price excess of loss layers and compare reinsurance programmes by cost and capital.",
                      "Free, in your browser: your data stays on your computer."),
  portfolio = paste("Join lines of business with a copula: VaR, TVaR, diversification and the Solvency II",
                    "standard formula. Free, in your browser: your data stays on your computer."),
  "rate-change" = paste("Split the premium change of your renewals into exposure, terms and rate (RARC), with price",
                        "adequacy and plan vs actual. Free, in your browser: your data stays on your computer."),
  "claims-inflation" = paste("Tell claims inflation from the mix of claims and large losses, with the trends of frequency",
                             "and severity. Free, in your browser: your data stays on your computer."),
  "data-check" = paste("Find and fix the errors of a claims listing: repeats, dates, amounts and spellings, with a record",
                       "of every change. Free, in your browser: your data stays on your computer.")
)
screenshots <- c(simulator = "simulator", distribution = "distribution", glm = "glm-rates",
                 reserving = "reserving", reinsurance = "reinsurance", portfolio = "portfolio",
                 "rate-change" = "rate-change", "claims-inflation" = "claims-inflation", "data-check" = "data-check")
site <- sub("wasm/?$", "", repo)
html_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}
page_head <- function(tool) {
  meta <- function(attr, name, value) sprintf("<meta %s=\"%s\" content=\"%s\">", attr, name, html_escape(value))
  c(meta("name", "description", descriptions[[tool]]),
    meta("property", "og:title", titles[[tool]]),
    meta("property", "og:description", descriptions[[tool]]),
    meta("property", "og:url", paste0(site, "apps/", tool, "/")),
    meta("property", "og:image", paste0(site, "screenshots/", screenshots[[tool]], ".png")),
    meta("property", "og:image:alt", paste("A screenshot of", titles[[tool]])),
    meta("name", "twitter:card", "summary_large_image"),
    # the website's icons, two folders up
    "<link rel=\"icon\" type=\"image/png\" sizes=\"96x96\" href=\"../../favicon-96x96.png\">",
    "<link rel=\"icon\" type=\"image/svg+xml\" href=\"../../favicon.svg\">",
    "<link rel=\"icon\" sizes=\"any\" href=\"../../favicon.ico\">",
    "<link rel=\"apple-touch-icon\" sizes=\"180x180\" href=\"../../apple-touch-icon.png\">",
    # for accessibility: shinylive's light grey "Loading packages..." is 2.8:1 on white, and
    # the frame it runs the tool in has no title for screen readers to announce
    "<style>.loading-status .loading-stage { color: #595959; }</style>",
    sprintf(paste0("<script>new MutationObserver(function () { var f = document.querySelector(",
                   "\"iframe.app-frame:not([title])\"); if (f) f.title = \"%s\"; })",
                   ".observe(document.documentElement, { childList: true, subtree: true });</script>"),
            gsub("[\"<>\\\\]", "", titles[[tool]])))
}

# Counts a click on a contact link as a GoatCounter event, named by the link: the email address,
# the author's LinkedIn page, or the company website. Like the page views, it records no personal
# data; the page the click was on goes as the event's referrer. The same function is in
# _pkgdown.yml for the rest of the site.
count_clicks_js <- paste0(
  "function netsimrCountClick(e){var a=e.target&&e.target.closest&&e.target.closest('a[href]');",
  "if(!a)return;var h=a.getAttribute('href')||'',n=null;",
  "if(h.indexOf('mailto:')===0)n='contact-email';",
  "else if(h.indexOf('linkedin.com/in/')>-1)n='contact-linkedin';",
  "else if(h.indexOf('https://netsimanalytics.com')===0)n='to-netsimanalytics';",
  "var g=window.goatcounter;if(n&&g&&g.count)g.count({path:n,title:a.textContent.trim().slice(0,80),",
  "referrer:location.href,event:true});}")

# Counts, in the same way, whether a tool was used: that its example was loaded, an analysis run and a report
# downloaded, each once a visit, and that the link to the custom tools page was followed (the tools' links
# send no referrer, so the page cannot tell). Only the event's name goes, with the tool's: never a file, an
# input or a result. The tools that calculate by themselves have no button to run: there it is the
# opening of a tab of results.
tab <- function(...) paste0(".navbar a[data-value=\"", c(...), "\"]", collapse = ",")
run_selectors <- c(
  simulator = "#RunSimulations,#RunSimulationsPhone",
  distribution = "button.btn-run",
  glm = "#fit_model",
  reserving = paste0(tab("development", "ultimates", "roll", "more", "large", "ifrs17", "munich", "uncertainty"), ",#run_bootstrap"),
  reinsurance = paste0(tab("experience", "exposure", "pricing", "catastrophe", "renewal"), ",#run_programmes,#run_search"),
  portfolio = "#run",
  "rate-change" = tab("rate", "adequacy", "plan"),
  "claims-inflation" = tab("change", "trends", "projection"),
  "data-check" = tab("problems", "fixes", "clean")
)
count_use_js <- function(tool) {
  events <- c(example = "#try_example,#settingsIO_load_example", run = run_selectors[[tool]],
              report = "a.netsimr-report-download:not(.disabled)", "to-custom-tools" = "a[href$=\"/articles/custom-tools.html\"]")
  names <- ifelse(names(events) == "to-custom-tools", names(events), paste0(names(events), "-", tool))
  paste0(
    "var netsimrUsed={};function netsimrCountUse(e){var t=e.target,g=window.goatcounter;if(!t||!t.closest||!g||!g.count)return;",
    # (of the other buttons of a mouse, only the middle one on a link opens it)
    "if(e.type==='auxclick'&&(e.button!==1||!t.closest('a[target]')))return;",
    "[", paste0("['", names, "','", events, "']", collapse = ","), "].forEach(function(x){",
    "if(netsimrUsed[x[0]]||!t.closest(x[1]))return;netsimrUsed[x[0]]=true;",
    "g.count({path:x[0],title:x[0],referrer:location.href,event:true});});}")
}

# A message over the page until the tool is ready. shinylive shows its own status while webR
# starts, then nothing for several seconds while the app installs NetSimR and builds the
# tool's page (bslib's Sass is compiled in the browser), and visitors left during that blank
# wait. The message repeats shinylive's status while there is one, and goes when the tool's
# Shiny session connects. The frames are the page's own, so the script can look inside them.
loading_cover <- function(tool) {
  css <- paste0(
    "#netsimr-loading{position:fixed;inset:0;z-index:10000;display:flex;align-items:center;",
    "justify-content:center;background:#fff;font-family:system-ui,-apple-system,'Segoe UI',",
    "Roboto,sans-serif;color:#1f2937;text-align:center;padding:1.5rem}",
    "#netsimr-loading .box{max-width:30rem}",
    "#netsimr-loading h1{font-size:1.35rem;font-weight:600;margin:1.1rem 0 .4rem}",
    "#netsimr-loading p{margin:.35rem 0;line-height:1.45}",
    "#netsimr-loading .step{color:#374151;font-weight:500;min-height:1.5em}",
    "#netsimr-loading .note{color:#595959;font-size:.92rem}",
    "#netsimr-loading .spin{width:2.6rem;height:2.6rem;margin:0 auto;border-radius:50%;",
    "border:.3rem solid #e5e7eb;border-top-color:#2563eb;animation:netsimr-spin 1s linear infinite}",
    "@keyframes netsimr-spin{to{transform:rotate(360deg)}}",
    "@media (prefers-reduced-motion:reduce){#netsimr-loading .spin{animation-duration:3s}}",
    # the tools follow the system's dark mode, so the message does too
    "@media (prefers-color-scheme:dark){#netsimr-loading{background:#0b1220;color:#e5e7eb}",
    "#netsimr-loading .step{color:#d1d5db}#netsimr-loading .note{color:#a3aab5}",
    "#netsimr-loading .spin{border-color:#374151;border-top-color:#60a5fa}}")
  js <- paste0(
    "(function(){",
    "var t0=Date.now(),seen=false;",
    "function app(w){try{if(w.Shiny&&w.Shiny.shinyapp&&w.Shiny.shinyapp.isConnected&&",
    "w.Shiny.shinyapp.isConnected())return w;}catch(e){}",
    "for(var i=0;i<w.frames.length;i++){var a=app(w.frames[i]);if(a)return a;}return null;}",
    "function tick(){var c=document.getElementById('netsimr-loading');if(!c)return;",
    # when the tool is ready: count clicks on its contact links (the About section) and its use, then go
    "var w=app(window);if(w){try{w.document.addEventListener('click',netsimrCountClick,true);",
    "w.document.addEventListener('auxclick',netsimrCountClick,true);",
    "w.document.addEventListener('click',netsimrCountUse,true);",
    "w.document.addEventListener('auxclick',netsimrCountUse,true);}catch(e){}c.remove();return;}",
    "var s=document.querySelector('.loading-status .loading-stage')||",
    "document.querySelector('.loading-status');",
    "var text;if(s&&s.textContent.trim()){seen=true;text=s.textContent.trim();}",
    # once shinylive's status has gone, the app is installing NetSimR and building its page
    "else text=seen?'Building the tool\u2026':'Starting R\u2026';",
    "if(Date.now()-t0>90000)text='This is taking longer than usual. Reloading the page usually helps.';",
    "var p=c.querySelector('.step');if(p.textContent!==text)p.textContent=text;",
    "setTimeout(tick,300);}",
    "if(document.readyState==='loading')document.addEventListener('DOMContentLoaded',tick);else tick();",
    "})();")
  list(head = c(sprintf("<style>%s</style>", css), sprintf("<script>%s</script>", count_clicks_js),
                sprintf("<script>%s</script>", count_use_js(tool))),
       body = c(paste0("<div id=\"netsimr-loading\" role=\"status\" aria-live=\"polite\"><div class=\"box\">",
           "<div class=\"spin\" aria-hidden=\"true\"></div>",
           sprintf("<h1>Loading %s</h1>", html_escape(titles[[tool]])),
           "<p class=\"step\">Starting R&hellip;</p>",
           "<p class=\"note\">R runs in your browser, so the first visit takes about 20 to 30 seconds. ",
           "Your data stays on your computer.</p></div></div>"),
                sprintf("<script>%s</script>", js)))
}

source_dir <- file.path(tempdir(), "netsimr-shinylive")
for (tool in names(tools)) {
  dir <- file.path(source_dir, tool)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  # the tool is looked up by name, so that shinylive does not take NetSimR for a package
  # to install from webR's repository, which has an old version
  # writexl (small, no dependencies) comes with the app, for the Excel downloads, whose
  # buttons are drawn when the page is built; readxl, which needs tibble and its
  # dependencies, only when a tool first reads an Excel file (netsimr_use_package())
  writeLines(c(
    "# written by pkgdown/shinylive-apps.R",
    "library(shiny)",
    sprintf("webr::install(c(\"NetSimR\", \"writexl\"), repos = c(\"%s\", \"https://repo.r-wasm.org\"))", repo),
    "options(netsimr.install_package = function(package) webr::install(package, repos = \"https://repo.r-wasm.org\"))",
    sprintf("getExportedValue(\"NetSimR\", \"%s\")()", tools[[tool]])
  ), file.path(dir, "app.R"))
  # the packages are downloaded when an app starts, not bundled with it: NetSimR is not on
  # webR's repository in this version, which bundling would look for
  shinylive::export(dir, out, subdir = tool, quiet = TRUE, wasm_packages = FALSE,
                    template_params = list(title = titles[[tool]]))
}
# each tool's page counts its visits with GoatCounter, as the rest of the website does
# (_pkgdown.yml), and what is used of it (count_use_js()): without cookies or personal data, and never the data uploaded to a tool,
# which stays in the browser. The installed package counts nothing.
# counted under /NetSimR/..., as the rest of the website is (_pkgdown.yml).
# On a first visit shinylive reloads the page once its service worker is ready (its
# load-shinylive-sw.js), which counted the visit twice, the second time with the page as its own
# referrer. So the count waits: a page without a controlling service worker is counted only if
# it is not about to reload (the worker never got ready, as where service workers are off), and
# the reloaded page is counted with the referrer of the first load.
goatcounter <- paste0(
  "<script>(function(){var key='netsimr-referrer',sw='serviceWorker' in navigator,",
  "first=sw&&!navigator.serviceWorker.controller,reloading=false,counted=false;",
  "if(first){try{sessionStorage.setItem(key,document.referrer)}catch(e){}}",
  "window.goatcounter={no_onload:true,path:function(p){return '/NetSimR'+p}};",
  "function count(){var g=window.goatcounter;if(counted||reloading||!g||!g.count)return;counted=true;var r=null;",
  "try{r=sessionStorage.getItem(key);sessionStorage.removeItem(key)}catch(e){}",
  "g.count(r!==null&&r!==location.href?{referrer:r}:{})}",
  "window.netsimrCountVisit=function(){if(!first)return count();",
  "navigator.serviceWorker.ready.then(function(){if(!navigator.serviceWorker.controller)reloading=true;else count()});",
  "setTimeout(count,10000)}})();</script>",
  "<script data-goatcounter=\"https://netsimanalytics.goatcounter.com/count\" ",
  "async src=\"https://gc.zgo.at/count.js\" onload=\"netsimrCountVisit()\"></script>")
for (tool in names(tools)) {
  page <- file.path(out, tool, "index.html")
  html <- readLines(page, warn = FALSE)
  head_end <- grep("</head>", html, fixed = TRUE)[1]
  if (is.na(head_end)) stop("no </head> in ", page)
  cover <- loading_cover(tool)
  html <- append(html, c(page_head(tool), cover$head, goatcounter), after = head_end - 1)
  # the message goes first in the body, so it shows before shinylive's script runs
  body_start <- grep("<body", html, fixed = TRUE)[1]
  if (is.na(body_start)) stop("no <body> in ", page)
  html <- append(html, cover$body, after = body_start)
  writeLines(html, page)
}

cat("Exported", length(tools), "tools to", out, "\n")
