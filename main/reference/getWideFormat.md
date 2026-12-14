# Get Wide Format

Returns the specified dataset as a
[`data.frame`](https://rdrr.io/r/base/data.frame.html) in so-called wide
format.

## Usage

``` r
getWideFormat(dataInput)
```

## Arguments

- dataInput:

  The dataset to convert to wide format.

## Value

A [`data.frame`](https://rdrr.io/r/base/data.frame.html) will be
returned.

## Details

In the wide format (unstacked), the data are presented with each
different data variable in a separate column, i.e., the different groups
are in separate columns. Cumulative general estimates use `cumEst`,
`cumSe`, and `cumDf` as column names, so the exported data can be passed
back to
[`getDataset()`](https://docs.rpact.org/main/reference/getDataset.md).

## See also

[`getLongFormat()`](https://docs.rpact.org/main/reference/getLongFormat.md)
for returning the dataset as a
[`data.frame`](https://rdrr.io/r/base/data.frame.html) in long format.
