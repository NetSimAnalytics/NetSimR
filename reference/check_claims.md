# Check a claims listing for errors

Goes through a listing of claims, such as an extract of a claims system,
and finds what would make an analysis of it wrong: values that cannot be
read, claims that are there twice, dates that cannot be right together,
amounts that do not add up, a class written in three ways.
[`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md)
then makes the fixes you choose and keeps a record of them.

## Usage

``` r
check_claims(
  data,
  columns,
  several_rows = FALSE,
  as_at = Sys.Date(),
  tolerance = 1,
  unusual = 4.5,
  rare = 5,
  day_first = NA,
  dec = "."
)
```

## Arguments

- data:

  A data frame, a row per claim or, with `several_rows`, per payment or
  valuation. Dates and amounts can be text, as in a file read without
  conversion.

- columns:

  The columns of `data` by what they hold, a named character vector or
  list. The names are any of `claim`, `policy`, `loss_date`,
  `report_date`, `close_date`, `policy_start`, `policy_end`, `valued`
  (the date a row's amounts are as at), `status`, `type`, `class`,
  `paid`, `outstanding` and `incurred`. The other columns are kept as
  they are.

- several_rows:

  TRUE when a claim can have several rows.

- as_at:

  The date of the extract: dates after it are errors. Today by default.

- tolerance:

  The difference up to which paid and outstanding add up to the
  incurred.

- unusual:

  How far above the others an amount is unusual, in standard deviations
  of its logarithm.

- rare:

  Values of a type or class with fewer rows than this are pointed out.

- day_first:

  Whether the day comes before the month in dates such as 03/04/2024; NA
  to tell it from the dates themselves.

- dec:

  The decimal mark of amounts that are text, "." or ",".

## Value

A list of class `netsimr_claims_check`:

- issues:

  a data frame with a row per problem found, the errors first: its `id`,
  the `problem` in words, its `severity` ("error", "warning" or "note"),
  the number of `rows` and `claims`, the `share` of the rows, the
  `amount` those rows cost, and the fix `suggested`, "leave" for none;

- rows:

  for each problem, the numbers of its rows in `data`;

- notes:

  for each problem, a word on each of those rows, if there is one;

- fixes:

  for each check made, found or not, the fixes
  [`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md)
  can make;

- fields:

  for each check made, what the columns it looks at hold;

- profile:

  a data frame with a row per column of `data`: how full it is, its
  different values and its range;

- totals:

  the rows, claims and total amounts as read;

- either_order:

  the number of dates by column that could be read either way.

The other elements are what
[`clean_claims()`](https://netsimr.netsimanalytics.com/reference/clean_claims.md)
needs.

## Details

The checks are, for the columns given:

- **Rows**: empty rows, rows of totals ("Total", "Subtotal GBP"), rows
  that repeat another in full, a claim number on several rows.

- **Reading**: text that is not a date or a number; dates with the day
  and the month the other way round than in the rest of their column;
  Excel's day numbers; dates that stand for none, such as 1900-01-01.

- **Dates**: after `as_at`; reported before the loss; closed before it
  was reported; a loss outside the policy's period; a policy that ends
  before it starts.

- **Amounts**: thousands read as decimals, such as 1.245 of a European
  file (and 30.000, when the amounts are text); amounts written in
  another currency than the rest; missing (but for the outstanding of a
  closed claim); below 0; paid and outstanding that do not add up to the
  incurred; amounts far above the others; claims that cost nothing.

- **Status**: closed claims with an outstanding amount or without a date
  closed; open claims with a date closed or with nothing outstanding; a
  status that is neither.

- **Groups**: the same type, class or status written in several ways; a
  rare value one letter away from a common one; values with few rows;
  missing values.

With `several_rows`, a claim may have a row for each payment or, with
the column `valued`, for each valuation. The totals are of all the
payments, or of the latest valuation of each claim, whose rows are added
up if it has several of that date. In both, its number is expected more
than once, an amount may be below 0, a row that repeats another may be a
second payment, and the claims whose rows have different dates of loss,
policies, types or classes are found instead.

An amount is far above the others when its logarithm is more than
`unusual` standard deviations over the middle one, the standard
deviation taken from the quartiles so that the large ones do not hide
themselves. It is compared with those of its type of claim when there
are 30 or more. A large claim is not an error: the check says where to
look.

In a date such as 03/04/2024 nothing says whether the day or the month
comes first. The dates of the column with a part above 12 tell, or else
those of the other columns; where there are none the day is taken to
come first, and `either_order` of the result counts those dates.

## See also

[`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md);
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
makes a triangle of a listing;
[`run_shiny_data_check_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md)
does this on a page.

## Examples

``` r
columns <- c(claim = "ClaimNo", policy = "PolicyNo", loss_date = "LossDate",
             report_date = "Reported", close_date = "Closed", policy_start = "PolicyStart",
             policy_end = "PolicyEnd", status = "Status", type = "Cause", paid = "Paid",
             outstanding = "Outstanding", incurred = "Incurred")
check <- check_claims(messy_claims, columns, as_at = "2025-12-31")
check
#> 1,225 rows, 1,201 claims
#>  id                
#>  total_row         
#>  unread:loss_date  
#>  unread:paid       
#>  strange:close_date
#>  spelling:type     
#>  copy              
#>  repeated          
#>  future:close_date 
#>  report_first      
#>  outside_policy    
#>  missing:paid      
#>  negative:paid     
#>  negative:incurred 
#>  not_adding        
#>  closed_reserve    
#>  order:loss_date   
#>  typo:type         
#>  missing:type      
#>  large             
#>  rare:type         
#>  problem                                                          severity rows
#>  Rows that look like a total                                      error     1  
#>  Date of loss: not a date                                         error     4  
#>  Paid: not a number                                               error     3  
#>  Date closed: a date that stands for none, or before 1950         error     6  
#>  Type of claim: the same value written in several ways            error    60  
#>  Rows that repeat an earlier row in full                          error    18  
#>  Claim numbers on more than one row                               error    12  
#>  Date closed: after 2025-12-31                                    error     3  
#>  Reported before the loss                                         error     9  
#>  The loss is outside the policy's period                          error     8  
#>  Paid: missing                                                    error     7  
#>  Paid: below 0                                                    error     5  
#>  Incurred: below 0                                                error     5  
#>  Paid and outstanding do not add up to the incurred               error    12  
#>  Closed claims with an outstanding amount                         error    16  
#>  Date of loss: day and month the other way round than in the rest warning   5  
#>  Type of claim: a rare value a letter away from a common one      warning   3  
#>  Type of claim: missing                                           warning  14  
#>  Amounts far above the others                                     warning   2  
#>  Type of claim: values with fewer than 5 rows                     note      3  
#>  suggested
#>  remove   
#>  leave    
#>  leave    
#>  leave    
#>  use      
#>  remove   
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
#>  leave    
# the rows of a problem
messy_claims[check$rows$not_adding, ]
#>       ClaimNo PolicyNo   LossDate   Reported     Closed PolicyStart  PolicyEnd
#> 2    CL100002   P20676 01/01/2021 08/01/2021 18/04/2022  15/12/2020 14/12/2021
#> 127  CL100127   P25955 17/07/2021 25/07/2021 19/02/2022  18/02/2021 17/02/2022
#> 308  CL100308   P26601 14/05/2022 22/05/2022 12/10/2022  06/07/2021 05/07/2022
#> 411  CL100411   P23624 17/11/2022 04/12/2022 18/04/2023  22/01/2022 21/01/2023
#> 627  CL100627   P28718 26/09/2023 20/11/2023 14/02/2024  04/05/2023 02/05/2024
#> 708  CL100708   P22275 20/01/2024 25/01/2024 26/04/2024  25/08/2023 23/08/2024
#> 900  CL100900   P27521 04/10/2024 05/10/2024 29/10/2024  20/11/2023 18/11/2024
#> 958  CL100958   P27725 01/01/2025 10/01/2025 14/12/2025  30/11/2024 29/11/2025
#> 977  CL100977   P28430 20/01/2025 02/02/2025 14/09/2025  10/03/2024 09/03/2025
#> 1020 CL101020   P22838 01/04/2025 18/04/2025 18/12/2025  24/09/2024 23/09/2025
#> 1099 CL101099   P25692 29/07/2025 31/07/2025 03/09/2025  12/06/2025 11/06/2026
#> 1125 CL101125   P27414 13/09/2025 19/10/2025 09/11/2025  15/08/2025 14/08/2026
#>                   Cause Region Status Paid Outstanding Incurred
#> 2                Injury   West Closed  962           0      812
#> 127  Third party damage   West Closed 7290           0     7940
#> 308   Accidental damage   West Closed 4279           0     4329
#> 411   Accidental damage   East Closed 2787           0     3537
#> 627  Third party damage  North Closed  926           0     1376
#> 708   Accidental damage  North Closed 1847           0     2597
#> 900              Injury  North Closed 6175           0     6525
#> 958  Third party damage   West Closed 1275           0     2125
#> 977  Third party damage   West Closed 1193           0     1543
#> 1020 Third party damage   East Closed  651           0     1301
#> 1099  Accidental damage   East Closed  877           0     1327
#> 1125  Accidental damage  North Closed 1757           0     2507
```
