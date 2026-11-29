# Draw a chart of the tools

Draws the chart on the current graphics device, with base graphics: the
page's charts are drawn this way (shiny's renderPlot() prints the chart
a plot expression returns).

## Usage

``` r
# S3 method for class 'netsimr_chart'
print(x, ...)

# S3 method for class 'netsimr_chart'
plot(x, ...)
```

## Arguments

- x:

  A chart, from netsimr_chart_model().

- ...:

  Not used.

## Value

The chart, invisibly.
