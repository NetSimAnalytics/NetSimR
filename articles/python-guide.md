# Using NetSimR from Python

If your data work is in Python and you want a method that NetSimR has,
you don’t need to rewrite it. Let R do that one step: Python writes a
file, R reads it and writes the answer, and Python reads that.

It takes two short files, and either one can be tested alone.

## What you need

- R, with NetSimR installed: `install.packages("NetSimR")`
- Python with pandas

## The R half

Save this as `reserve.R`:

``` r

library(NetSimR)
files <- commandArgs(trailingOnly = TRUE)
claims <- read.csv(files[1])
paid <- as_triangle(claims, "accident_year", "development_year", "paid", cumulative = FALSE)
fit <- chain_ladder(paid)
write.csv(fit$by_origin, files[2], row.names = FALSE)
```

## The Python half

Save this beside it as `reserve.py`:

``` python
import subprocess
import tempfile
from pathlib import Path

import pandas as pd

RSCRIPT = "Rscript"  # or its full path, such as C:/Program Files/R/R-4.6.2/bin/Rscript.exe


def reserves(claims: pd.DataFrame) -> pd.DataFrame:
    """Chain ladder reserves of a table of payments, worked out by NetSimR."""
    with tempfile.TemporaryDirectory() as folder:
        sent, received = Path(folder) / "claims.csv", Path(folder) / "reserves.csv"
        claims.to_csv(sent, index=False)
        run = subprocess.run([RSCRIPT, "reserve.R", str(sent), str(received)],
                             capture_output=True, text=True)
        if run.returncode != 0:
            raise RuntimeError(run.stderr)
        return pd.read_csv(received)


claims = pd.read_csv("claims.csv")
result = reserves(claims)
print(result[["origin", "latest", "ultimate", "ibnr"]].round(0))
print("Total IBNR:", round(result["ibnr"].sum()))
```

## Try it

This makes the example file in R, from claims that come with the
package:

``` r

write.csv(NetSimR::simulated_motor_claims, "claims.csv", row.names = FALSE)
```

Then run `python reserve.py`. The last line should read:

    Total IBNR: 15018544

## If it doesn’t work

| Message | Cause |
|:---|:---|
| The file `Rscript` can’t be found | R isn’t on the system’s path. Put the full path of `Rscript` in `RSCRIPT` |
| There is no package called ‘NetSimR’ | It is installed for another version of R, or not at all |
| Anything else | Python shows R’s own message. Run `Rscript reserve.R claims.csv out.csv` on its own to see it alone |

## Good habits

- **Pass a seed** to anything simulated, so that a result can be
  repeated.
- **Record the version** of NetSimR with the results:
  `packageVersion("NetSimR")`.
- **Send many things at once.** Starting R takes a moment, so send all
  the classes in one file rather than one call for each.

## Another way

[rpy2](https://rpy2.github.io/) runs R inside Python and passes tables
in memory. It suits many small calls, but Python and R then have to be
set up to work together. Two files are easier to install, and to explain
to IT.

The other methods work the same way: see the [list of
functions](https://netsimr.netsimanalytics.com/reference/index.md).
