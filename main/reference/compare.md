# Start or Extend a Trial Comparison

S3 generic for comparing trial planning objects and analysis results.
The `ParameterSet` method creates a comparison or appends to an existing
`TrialComparison`.

The `ParameterSet` method starts or extends a trial comparison.

## Usage

``` r
compare(x, y, ..., includeMaster = NA, combine = NA, useVectorArguments = TRUE)

# S3 method for class 'ParameterSet'
compare(x, y, ..., includeMaster = NA, combine = NA, useVectorArguments = TRUE)
```

## Arguments

- x:

  A supported object described below, or a `TrialComparison`.

- y:

  A supported object, list of supported objects, or `TrialComparison` to
  add. May also be a named list of parameter variations.

- ...:

  Additional objects to add or named arguments to vary in a trial design
  plan, analysis result, or stage result. With neither `y` nor `...`,
  the comparison contains only `x` or the objects already contained in
  `x`.

- includeMaster:

  For parameter variations, whether to retain the original object as the
  first entry. The default `NA` retains it for one variant and omits it
  for multiple variants.

- combine:

  If `TRUE`, calculate all combinations of distinct values, with the
  first parameter varying fastest. `FALSE` and the default `NA` pair
  values by position.

- useVectorArguments:

  Whether to batch compatible scenarios in a single constructor call.
  The default `TRUE` can return one plan with multiple scenarios. Use
  `FALSE` to return a separate plan per scenario.

## Value

A `TrialComparison`. When `x` is already a comparison, it is modified by
reference when objects or variations are supplied.

## Details

For supported `ParameterSet` objects, `compare(x, y)` calls
[`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md)
with `x` and `y`. Supported classes are `TrialDesign`,
`TrialDesignCharacteristics`, `TrialDesignPlan`, `SimulationResults`,
`PowerAndAverageSampleNumberResult`, `EventProbabilities`,
`NumberOfSubjects`, `ConditionalPowerResults` (including subclasses),
`PerformanceScore`, `FisherInformation`,
`TrialDesignOptimalConditionalErrorCharacteristics`, `AnalysisResults`,
`StageResults`, `Dataset`, and `ClosedCombinationTestResults`. When
supplied with objects, the input validation and collection rules of
[`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md)
apply, and objects are retained by reference.

To calculate variants, supply named arguments directly or in a named
list. The starting plan or result supplies the other inputs. Use exact
argument names from the planning function. For results from
[`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
or
[`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md),
you can vary `thetaH0` or `stage`. Each analysis variant uses the
original design and full dataset. If a saved result lacks these inputs,
recreate it with the original analysis function. Use `includeMaster` to
retain the starting object alongside the variants. An existing
comparison must contain exactly one supported plan or result. By
default, values are paired by position and length-one inputs are reused.
With `combine = TRUE`, each combination of distinct values gives one
variant. Use a list of values for a parameter that takes a vector in
each variant, for example `stDev = list(c(1, 2), c(2, 3))`.

## See also

[`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md),
[`add()`](https://docs.rpact.org/main/reference/add.md),
[`delete()`](https://docs.rpact.org/main/reference/delete.md),
[`fetch.TrialComparison()`](https://docs.rpact.org/main/reference/fetch.TrialComparison.md),
[`getObjects()`](https://docs.rpact.org/main/reference/getObjects.md)

## Examples

``` r
comp <- getDesignInverseNormal(kMax = 2) |>
    compare(getSampleSizeMeans(alternative = 0.2)) |>
    compare(getSampleSizeMeans(alternative = 0.59))
length(comp)
#> [1] 3
getSampleSizeMeans(alternative = 1) |> compare(stDev = 2)
#> Sample size calculation comparison
#> 
#> 2 objects; 2 comparison rows; 25 columns.
#> 
#> Object types:
#>     Sample size means : 2
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1
#>     Significance level       : 0.025
#>     Type II error rate       : 0.2
#>     Number of subjects fixed : 33.42952, 127.53157
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
getSampleSizeMeans(alternative = 1) |> compare(stDev = c(1, 2, 3))
#> Sample size calculation comparison
#> 
#> 3 objects; 3 comparison rows; 25 columns.
#> 
#> Object types:
#>     Sample size means : 3
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1
#>     Significance level       : 0.025
#>     Type II error rate       : 0.2
#>     Number of subjects fixed : 33.42952, 284.49319
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
getSampleSizeMeans(alternative = 1) |> compare(list(stDev = c(1, 2, 3)))
#> Sample size calculation comparison
#> 
#> 3 objects; 3 comparison rows; 25 columns.
#> 
#> Object types:
#>     Sample size means : 3
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1
#>     Significance level       : 0.025
#>     Type II error rate       : 0.2
#>     Number of subjects fixed : 33.42952, 284.49319
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
getSampleSizeMeans(alternative = 1) |>
    compare(stDev = c(1, 2, 3), alternative = c(1, 2), combine = TRUE)
#> Sample size calculation comparison
#> 
#> 6 objects; 6 comparison rows; 25 columns.
#> 
#> Object types:
#>     Sample size means : 6
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1
#>     Significance level       : 0.025
#>     Type II error rate       : 0.2
#>     Number of subjects fixed : 10.17997, 284.49319
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
```
