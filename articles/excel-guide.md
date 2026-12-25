# Using NetSimR with Excel

You don’t have to leave Excel to use NetSimR. Three ways, from the
easiest:

|  | You need | Good for |
|:---|:---|:---|
| [The tools in your browser](#tools) | Nothing installed | Looking at a triangle, a layer or a set of claims |
| [A script between two workbooks](#script) | R | The same job every month or quarter |
| [Formulas in the workbook](#formulas) | Excel | Checking one figure by hand |

## 1. The tools in your browser

1.  Open a tool on the [Try
    online](https://netsimr.netsimanalytics.com/articles/try-online.md)
    page. Your file stays on your computer.
2.  Choose **Upload a file** (in NetGLM, **CSV or Excel file**) and pick
    your workbook. The tool reads its **first sheet**, with the column
    names in the first row.
3.  For small tables, such as the premiums and loss ratios in
    NetReserve, copy the column in Excel and paste it into the tool’s
    table.
4.  Download the results as an Excel workbook, or the report as a page.

**If a file doesn’t load**, look for a title above the column names,
merged cells, or totals under the data. Remove them, or copy the plain
table to a new workbook.

## 2. A script between two workbooks

This reads payments from `claims.xlsx`, reserves them, and writes
`reserves.xlsx`. The first sheet needs the columns `accident_year`,
`development_year` and `paid`, with a row for each year’s payments.

``` r

library(NetSimR)

claims <- as.data.frame(readxl::read_excel("claims.xlsx"))
paid <- as_triangle(claims, "accident_year", "development_year", "paid", cumulative = FALSE)
fit <- chain_ladder(paid)

writexl::write_xlsx(list(
  Reserves = fit$by_origin,
  Triangle = data.frame(origin = rownames(paid), paid, check.names = FALSE)
), "reserves.xlsx")
```

- **Your payments are cumulative?** Use `cumulative = TRUE`.
- **Next time**, replace `claims.xlsx` and run it again.
- **Part way through a year?** The latest year of development is then
  incomplete, and yearly factors would mislead.
  [`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
  makes a triangle of accident years by quarter from a listing of
  payments with their dates.
- **Keep the output separate** from the workbook you work in: the script
  writes the whole file anew each time.

It needs three packages:
`install.packages(c("NetSimR", "readxl", "writexl"))`.

## 3. Formulas in the workbook

The expected cost of a claim up to a limit has a formula, so Excel can
check it. With the parameters in named cells:

**Lognormal**, with `mu`, `sigma` and `cap`, as
`LNormCappedMean(cap, mu, sigma)`:

    =EXP(mu+sigma^2/2)*NORM.S.DIST((LN(cap)-mu-sigma^2)/sigma,TRUE)+cap*(1-NORM.S.DIST((LN(cap)-mu)/sigma,TRUE))

**Pareto**, with `x_m` (the smallest claim), `alpha` (not 1) and a `cap`
above `x_m`, as `ParetoCappedMean(cap, x_m, alpha)`:

    =(alpha*x_m-x_m^alpha*cap^(1-alpha))/(alpha-1)

Check that you have typed them well:

|           | Parameters             |       Cap | Expected cost |
|:----------|:-----------------------|----------:|--------------:|
| Lognormal | mu 9, sigma 1.5        |   100,000 |     18,910.01 |
| Pareto    | x_m 100,000, alpha 1.5 | 1,000,000 |    236,754.45 |

The cost of a **layer** is the figure at its top less the figure at its
bottom.

If a workbook has grown into something your team depends on, see [custom
tools](https://netsimr.netsimanalytics.com/articles/custom-tools.md).
