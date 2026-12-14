# Get Test Actions

Returns test actions.

## Usage

``` r
getTestActions(stageResults, ...)
```

## Arguments

- stageResults:

  The results at given stage, obtained from
  [`getStageResults()`](https://docs.rpact.org/v4.4.0/reference/getStageResults.md).

- ...:

  Only available for backward compatibility.

## Value

Returns a [`character`](https://rdrr.io/r/base/character.html) vector of
length `kMax` Returns a [`numeric`](https://rdrr.io/r/base/numeric.html)
vector of length `kMax` containing the test actions of each stage.

## Details

Returns the test actions of the specified design and stage results at
the specified stage.

## See also

Other analysis functions:
[`getAnalysisResults()`](https://docs.rpact.org/v4.4.0/reference/getAnalysisResults.md),
[`getClosedCombinationTestResults()`](https://docs.rpact.org/v4.4.0/reference/getClosedCombinationTestResults.md),
[`getClosedConditionalDunnettTestResults()`](https://docs.rpact.org/v4.4.0/reference/getClosedConditionalDunnettTestResults.md),
[`getConditionalPower()`](https://docs.rpact.org/v4.4.0/reference/getConditionalPower.md),
[`getConditionalRejectionProbabilities()`](https://docs.rpact.org/v4.4.0/reference/getConditionalRejectionProbabilities.md),
[`getFinalConfidenceInterval()`](https://docs.rpact.org/v4.4.0/reference/getFinalConfidenceInterval.md),
[`getFinalPValue()`](https://docs.rpact.org/v4.4.0/reference/getFinalPValue.md),
[`getRepeatedConfidenceIntervals()`](https://docs.rpact.org/v4.4.0/reference/getRepeatedConfidenceIntervals.md),
[`getRepeatedPValues()`](https://docs.rpact.org/v4.4.0/reference/getRepeatedPValues.md),
[`getStageResults()`](https://docs.rpact.org/v4.4.0/reference/getStageResults.md)

## Examples

``` r
if (FALSE) { # \dontrun{
design <- getDesignInverseNormal(kMax = 2)
data <- getDataset(
    n      = c( 20,  30),
    means  = c( 50,  51),
    stDevs = c(130, 140)
)
getTestActions(getStageResults(design, dataInput = data))
} # }
```
