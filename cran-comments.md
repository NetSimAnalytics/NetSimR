[DRAFT. Before submitting: fill in the lines marked TO FILL IN, and delete this line.]

## Release summary

NetSimR 0.4.1 corrects functions of 0.4.0 that could give wrong results, which
is why it comes so soon after it. For example:

* as_triangle() read a table of incremental claims for years developed by
  quarter as if the quarters still to come had no claims, so the reserves were
  far too low.
* pareto_rating() priced a layer too high on average when it estimated the
  Pareto parameter from few losses.
* inflation_adjusted_chain_ladder() and discount_reserves() paid the whole of a
  tail in a single period.
* munich_chain_ladder() gave no ultimates when paid and incurred claims were
  equal in a development period.
* simulate_portfolio() gave the mean as the tail value at risk of a line with
  losses in very few years.
* compare_reinsurance() did not charge unlimited reinstatements, and left out a
  part of a programme that it did not know, without a message.

NEWS lists the others.

The version also adds functions for reserving, reinsurance, capital and
pricing, and three Shiny tools: run_shiny_rate_change_tool(),
run_shiny_claims_inflation_tool() and run_shiny_data_check_tool().

* No exported function was removed. In discount_reserves(), tail_periods comes
  after ... and must now be named. technical_premium() refuses an expected loss
  above what the layer can pay.
* Dependencies: digest is a new import, for the fingerprints of data in the
  tools, and shiny is needed from 1.9.0 (it was 1.8.1).
* The tests that take several seconds are skipped on CRAN, as those of the Shiny
  tools' servers were, and run on continuous integration. On our machine the
  tests then take as long as those of 0.4.0.

We do not plan another release for some months.

## Test environments

* local Windows 11 x64, R 4.6.2 (ucrt), R CMD check --as-cran, also with
  _R_CHECK_DEPENDS_ONLY_=true
* win-builder: [TO FILL IN: R-devel, R-release and R-oldrelease, with their
  revisions, notes and check times]
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release,
  oldrel-1, and R 4.1 with only the required packages)

## R CMD check results

[TO FILL IN from the check of version 0.4.1; 0.4.0.9000 had 0 errors, 0 warnings
and 1 note, on its development version number]

The incoming checks on CRAN's machines may give these notes:

* Possibly misspelled words in DESCRIPTION: Benktander, Bernegger,
  Bornhuetter, Buhlmann, Merz, Straub, Tweedie, Wuthrich, MBBEFD, IBNR,
  LogNormal, reinstatements, generalised and programmes. These are the
  surnames of the authors of the methods (Benktander, Bernegger, Bornhuetter
  and Ferguson, Buhlmann and Straub, Merz and Wuthrich, Tweedie); MBBEFD is
  the name of Bernegger's class of distributions, IBNR (incurred but not
  reported) and reinstatements are terms of insurance, LogNormal is the name
  the package gives the distribution, and generalised and programmes are
  British spellings, all as intended.
* The references in the Description field point to articles on
  www.theactuary.com. The site answers automated requests with HTTP 403 (a
  Cloudflare browser check), so the URL check may flag them; the links open
  normally in a web browser.
* [TO FILL IN: keep only if win-builder reports it again] win-builder could not
  connect to the package's website, https://netsimr.netsimanalytics.com/, for
  0.4.0 ("SSL connect error ... Connection was reset"). It moved to this domain
  in November 2026 and is served by GitHub Pages with a valid certificate; some
  networks filter domains that are new. The site opens normally in a web
  browser.

## Reverse dependencies

There are no reverse dependencies on CRAN.
