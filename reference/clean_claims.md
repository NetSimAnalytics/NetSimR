# Fix the errors of a claims listing, with a record of every change

Makes the fixes chosen for the problems
[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md)
found, and gives the clean listing with what was done: the rows removed,
the cells changed, what each fix did to the number of claims and to the
totals, and how the totals compare with those of the ledger.

## Usage

``` r
clean_claims(
  check,
  fixes = "suggested",
  reasons = NULL,
  controls = NULL,
  control_tolerance = 1
)
```

## Arguments

- check:

  The result of
  [`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md).

- fixes:

  The fixes, a character vector named by the `id` of the problems; those
  not named are left. Or "suggested": the fixes that cannot do harm,
  which are to remove empty rows, totals and, with one row per claim and
  its number, copies, and to write a value the common way.

- reasons:

  Why, a character vector named by the `id` of the problems, for the
  record.

- controls:

  Totals to compare with, such as the ledger's: numbers named by any of
  `claims`, `paid`, `outstanding` and `incurred`.

- control_tolerance:

  The difference up to which an amount agrees with its control total.

## Value

A list of class `netsimr_clean_claims`:

- data:

  the clean listing, with the columns of the file;

- log:

  a data frame with a row for each problem in the order of the fixes:
  its `id`, the `problem`, the `fix`, the `rows` it was about, the rows
  `removed` and the `cells` changed, what that added to the number of
  `claims` and to the totals of `paid`, `outstanding` and `incurred`,
  and the `reason`;

- changes:

  a data frame with a row for each cell changed: the `row` of the file,
  the `claim`, the `column`, what it was `from` as in the file, `to`,
  and the `id` of the problem;

- removed:

  the rows removed, as in the file, with their `row` and the `id` of the
  problem;

- totals:

  the rows, claims and total amounts, as read and clean;

- years:

  the claims and their cost by year of loss, as read and clean, or NULL
  without a date of loss;

- reconciliation:

  the totals beside the control totals, or NULL without any;

- remaining:

  the problems of the clean listing, as in `check$issues`, with the
  `fix` chosen for them.

## Details

Every problem can have one of these:

- "leave": nothing is done, and it stays on the list of what is open;

- "accept": nothing is done as the data is right, for a reason given in
  `reasons`;

- "remove": its rows are removed;

- a fix of its own, one of `check$fixes[[id]]`, such as "use" to write a
  class the common way, "add_up" for the rows of a claim, "swap" for two
  dates, "zero", or "work_out" for an amount missing beside the other
  two.

The fixes are made in a fixed order (what cannot be read, spellings,
rows there twice, dates, amounts, status, missing values), each on what
the ones before it left: a row removed as a copy is not added up again.
A fix is therefore sometimes of other rows than the check counted. What
a fix brings about is fixed too, as long as a fix was chosen for that
problem: the fixes are made again, up to five times, until there is
nothing left for them to do (but those of rare or large values, which
are judged once). The clean listing is then checked again: `remaining`
has what is left, including what a fix brought about.

A paid or outstanding amount that is changed changes the incurred too
where they added up before.

The clean listing has dates as dates and amounts as numbers. Text in
such a column that cannot be read, and for which no fix was chosen, is
empty in it: the record says so.

## See also

[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md)

## Examples

``` r
columns <- c(claim = "ClaimNo", loss_date = "LossDate", report_date = "Reported",
             status = "Status", type = "Cause", paid = "Paid", outstanding = "Outstanding",
             incurred = "Incurred")
check <- check_claims(messy_claims, columns, as_at = "2025-12-31")
clean <- clean_claims(check, c(copy = "remove", total_row = "remove", not_adding = "incurred"),
                      reasons = c(not_adding = "The system keeps the incurred by hand"))
clean
#> 1,225 rows read, 19 removed, 19 cells changed
#> 
#>  listing rows claims     paid outstanding incurred
#>  As read 1225   1201 18176413      379680 18660701
#>    Clean 1206   1200  9031775      189840  9268019
#> 
#> Fixes
#>  id         fix      rows removed cells
#>  total_row  remove    1    1       0   
#>  copy       remove   18   18       0   
#>  not_adding incurred 12    0      12   
#> 
#> Still open
#>  id                severity rows
#>  unread:loss_date  error     4  
#>  unread:paid       error     3  
#>  spelling:type     error    60  
#>  repeated          error    12  
#>  report_first      error     9  
#>  missing:paid      error     7  
#>  negative:paid     error     5  
#>  negative:incurred error     5  
#>  closed_reserve    error    16  
#>  order:loss_date   warning   5  
#>  typo:type         warning   3  
#>  missing:type      warning  14  
#>  large             warning   2  
#>  rare:type         note      3  
head(clean$changes)
#>   row    claim   column from   to         id
#> 1   2 CL100002 Incurred  812  962 not_adding
#> 2 127 CL100127 Incurred 7940 7290 not_adding
#> 3 308 CL100308 Incurred 4329 4279 not_adding
#> 4 411 CL100411 Incurred 3537 2787 not_adding
#> 5 627 CL100627 Incurred 1376  926 not_adding
#> 6 708 CL100708 Incurred 2597 1847 not_adding
```
