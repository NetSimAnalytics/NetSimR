# A listing of motor claims with errors in it

1,200 simulated motor claims of 2021 to 2025 as a claims system may
export them, all text, with errors put in on purpose: the example of
[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md)
and of the data check tool. A few claims are there twice, some dates
cannot be right, amounts do not add up, and the causes are written in
several ways. Nothing in it comes from a real book. The script that made
it is in the package's source, under data-raw.

## Usage

``` r
messy_claims
```

## Format

A data frame with 1,225 rows, the last one of totals, and 13 columns of
text:

- ClaimNo, PolicyNo:

  the numbers of the claim and of its policy;

- LossDate, Reported, Closed:

  when it happened, was reported and was closed;

- PolicyStart, PolicyEnd:

  the policy's period;

- Cause, Region:

  the type of claim, and where it happened;

- Status:

  Open or Closed;

- Paid, Outstanding, Incurred:

  what is paid, what is reserved and the two together.

## See also

[`run_shiny_data_check_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md)

## Examples

``` r
head(messy_claims)
#>    ClaimNo PolicyNo   LossDate   Reported     Closed PolicyStart  PolicyEnd
#> 1 CL100001   P26998 01/01/2021 02/01/2021 27/02/2021  18/06/2020 17/06/2021
#> 2 CL100002   P20676 01/01/2021 08/01/2021 18/04/2022  15/12/2020 14/12/2021
#> 3 CL100003   P25653 02/01/2021 12/01/2021 06/11/2021  26/04/2020 25/04/2021
#> 4 CL100004   P28838 02/01/2021 04/01/2021 06/03/2021  10/02/2020 08/02/2021
#> 5 CL100005   P25476 05/01/2021 22/02/2021 10/06/2021  07/06/2020 06/06/2021
#> 6 CL100006   P23109 05/01/2021 09/01/2021 26/06/2022  25/04/2020 24/04/2021
#>                Cause Region Status  Paid Outstanding Incurred
#> 1             Injury  South Closed 2,313           0    2,313
#> 2             Injury   West Closed   962           0      812
#> 3              THEFT   East Closed  8294           0     8294
#> 4 Third party damage  North Closed  3171           0     3171
#> 5 Third party damage  South Closed  3311         700     4011
#> 6 Third party damage   East Closed  2935           0     2935
table(messy_claims$Cause)
#> 
#>                       ACCIDENTAL DAMAGE   Accidental damage              INJURY 
#>                  15                  13                 446                   1 
#>              Injury               THEFT  THIRD PARTY DAMAGE               Theft 
#>                  88                   5                  11                  61 
#>  Third party damage          Windscreen           Windscren  accidental damage  
#>                 306                 246                   3                  15 
#>             injury               theft  third party damage  
#>                   3                   2                  10 
```
