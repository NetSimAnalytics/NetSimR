# IT and security fact sheet

For the people who approve software at an insurer, a reinsurer or a
consultancy. To keep or forward it, [download it as a
PDF](https://netsimr.netsimanalytics.com/netsimr-it-security-fact-sheet.pdf).

NetSimR is a free, open-source R package of actuarial methods for
non-life insurance, with eight tools that open in a web browser. It can
be used in two ways: installed in R, or on its website with nothing
installed. In both, **the data stays on the user’s computer.**

## In short

| Question | Installed in R | On the website |
|:---|:---|:---|
| Where are files read? | In the R session that runs the tool | In R running inside the user’s own browser |
| Is data sent to NetSim Analytics or anyone else? | No | No |
| Usage tracking | None | Page visits and the use of a few buttons are counted, without cookies; never files or results |
| Account or sign-in | None | None |
| Price and licence | Free, GPL-3 | Free, GPL-3 |

## What is installed

- **The package**, from
  [CRAN](https://CRAN.R-project.org/package=NetSimR), R’s official
  repository. It needs R 4.1 or later. It is written in R, with style
  sheets and scripts for its pages, and has no compiled code of its own.
- **The packages it needs**: Shiny, bslib and those they need, 31 in
  December 2026 besides those that come with R, all from CRAN. Some of
  these have compiled code. The list on a computer is given by
  `tools::package_dependencies("NetSimR", recursive = TRUE)`.
- **Optional packages**, only for some features: reading and writing
  Excel files (readxl, writexl), penalised regression (glmnet) and
  database queries (DBI with RSQLite, RPostgres or RODBC).
- **No administrator rights** are needed where R packages may be
  installed in the user’s own library.

## The network

- **Installed in R**, a tool is a page served by R to the browser on the
  same computer, at an address other computers cannot reach (127.0.0.1),
  unless whoever starts it chooses otherwise. NetSimR’s code sends
  nothing to the internet. The one connection it can open is to a
  database, when a user of the GLM tool enters its details. Links to
  websites open only when clicked, and the fonts and scripts are in the
  package.
- **On the website**, the page downloads R and its packages from
  `netsimr.netsimanalytics.com` and `repo.r-wasm.org`, then works in the
  browser’s memory. Visits are counted with GoatCounter (`gc.zgo.at` and
  `netsimanalytics.goatcounter.com`): the page, the referring site, and
  the browser type, screen size and country. In a tool, it also counts,
  with the same details, that its example was loaded, an analysis run, a
  report downloaded, or a contact link or the link to custom tools
  clicked: only that it happened and in which tool, never a file, an
  input or a result. The site is static pages on GitHub Pages, so there
  is no server of ours that could receive a file.
- **The reports** the tools write are single HTML files that load
  nothing from the internet.
- **How this was checked**: in December 2026 all eight tools were run in
  R and every tab opened while the browser’s requests were recorded; all
  went to the same computer. A report was opened in the same way and
  requested nothing else. On the website, a [test with a marked
  file](https://netsimr.netsimanalytics.com/articles/try-online.html#your-data-stays-on-your-computer)
  in November 2026 found none of it in the requests.

## Files and data

- **Uploaded files** go to R’s temporary folder, which R deletes when it
  closes, and are read into its memory. The tools make no other copy.
- **What is saved** is what the user downloads: reports, results and
  settings files. Shiny’s style sheets may also be cached in the user’s
  R folder; the cache holds no data.
- **Settings files** are plain text, and are read without running any
  code in them. They can hold figures of the work, such as premiums and
  ultimates, and the names typed in the sign-off: keep them as you keep
  the results. The GLM tool’s formulas accept only a list of permitted
  functions.
- **Databases**: the query box accepts a single SELECT statement.
  PostgreSQL and SQLite are opened read-only, and on SQL Server the
  query runs in a transaction that is always undone. Passwords are never
  saved; the server and user names are saved only if a box is ticked.
  Use an account with read-only access.
- **Personal data**: the methods need no names, addresses or policy
  numbers. Leave them out of the files. The names of who prepared and
  reviewed the work are optional, and go only into the settings file and
  the report.
- **On a shared server**: a company that hosts the tools itself is
  responsible for sign-in, encryption and logs, as for any Shiny
  application. The free tools have no sign-in of their own.

## Quality and upkeep

- **History**: on CRAN since August 2019, with 13 releases to
  December 2026. DOI
  [10.32614/CRAN.package.NetSimR](https://doi.org/10.32614/CRAN.package.NetSimR).
- **Tests**: thousands of automated checks, set to run on Windows, macOS
  and Linux when the code changes. CRAN also checks each release.
- **Results**: compared with other R packages and with published tables,
  in the [validation
  article](https://netsimr.netsimanalytics.com/articles/validation.html).
  The [validation evidence
  pack](https://netsimr.netsimanalytics.com/articles/validation-pack.html)
  is a PDF for the model inventory.
- **Open code**: every line and its history are on
  [GitHub](https://github.com/NetSimAnalytics/NetSimR), to read, scan or
  build internally.
- **Use of AI**: the tools use no AI service and send nothing to one.
  Since September 2026, much of the code and its documentation has been
  written with the help of an AI assistant (Claude, by Anthropic), as
  the public commit history shows. The author decides what is released,
  and the tests above cover that code like any other.
- **Support**: the free package comes without a warranty or a service
  agreement. A company can stay on the version it has approved, and keep
  its own copy.
- **Who maintains it**: Yiannis Parizas, [NetSim
  Analytics](https://netsimanalytics.com/), Cyprus.
- **Reporting a security problem**: <hello@netsimanalytics.com>.

## The licence: GPL-3

General information, not legal advice. The [licence
itself](https://www.gnu.org/licenses/gpl-3.0.html) is what counts.

- **May a company use it at work, commercially?** Yes. The licence
  limits neither the purpose nor the number of users, and there is no
  fee.
- **Must we publish our own code or models?** Not for using them
  internally. Section 2 of the licence lets anyone run and change the
  software without conditions, as long as copies are not passed to
  others.
- **Who owns the results?** The licence does not claim the figures,
  tables and conclusions a user produces.
- **May we send the HTML reports to clients, auditors or regulators?**
  Yes, freely. A report contains some of NetSimR’s scripts and styles,
  and [the author’s
  permission](https://github.com/NetSimAnalytics/NetSimR/blob/main/inst/COPYRIGHTS)
  lets you share them in it without the conditions of the GPL, whichever
  version wrote the report. Its fonts are under the SIL Open Font
  License, which allows this too.
- **When do conditions apply?** When a copy of NetSimR, or software
  based on it, is given to someone outside the company. It then has to
  be under GPL-3, with its source code available. Ask your legal team
  first.

Last checked on 24 December 2026, for NetSimR 0.4.0 and the version on
the website. The current sheet is at
[netsimr.netsimanalytics.com/articles/it-security.html](https://netsimr.netsimanalytics.com/articles/it-security.html).
