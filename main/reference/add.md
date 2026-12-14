# Add Objects to a Collection

S3 generic for adding objects. The `TrialComparison` method delegates to
`$add()` and modifies the existing comparison by reference.

The `TrialComparison` method appends objects to the comparison.

## Usage

``` r
add(x, ..., includeMaster = NA, combine = NA, useVectorArguments = TRUE)

# S3 method for class 'TrialComparison'
add(x, ..., includeMaster = NA, combine = NA, useVectorArguments = TRUE)
```

## Arguments

- x:

  An object supporting an `add()` method, such as a `TrialComparison`.

- ...:

  For `TrialComparison`, designs, plans, datasets, simulation or
  analysis results, lists or comparisons to append. The optional named
  argument `objects` is appended after the other arguments, with the
  same rules as
  [`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md).
  When the comparison contains one trial design plan, analysis result,
  or stage result, supply named parameter variations directly or as a
  named list, as described in
  [`compare()`](https://docs.rpact.org/main/reference/compare.md).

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

The modified comparison for `TrialComparison`.

## See also

[`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md),
[`compare()`](https://docs.rpact.org/main/reference/compare.md),
[`delete()`](https://docs.rpact.org/main/reference/delete.md)

## Examples

``` r
comparison <- getComparison(fixed = getDesignFixed())
comparison |> add(sequential = getDesignGroupSequential(kMax = 2))
#> Design comparison
#> 
#> 2 objects; 3 comparison rows; 20 columns.
#> 
#> Object types:
#>     Fixed sample size design : 1
#>     Group sequential design  : 1
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1, 2
#>     Significance level       : 0.025
#>     Type II error rate       : 0.2
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
comparison |> add(objects = list(other = getDesignFixed(alpha = 0.05)))
#> Design comparison
#> 
#> 3 objects; 4 comparison rows; 20 columns.
#> 
#> Object types:
#>     Fixed sample size design : 2
#>     Group sequential design  : 1
#> 
#> Observed metrics (across objects, stages and situations):
#>     Maximum number of stages : 1, 2
#>     Significance level       : 0.025, 0.050
#>     Type II error rate       : 0.2
#> 
#> Available operations:
#>     summary(x)                        : Compare differences
#>     as.data.frame(x)                  : Access all data
#>     plot(x, xAxis = ..., yAxis = ...) : Plot selected parameters
#>     getObjects(x)                     : Access contained objects
getComparison(getSampleSizeMeans(alternative = 1)) |> add(stDev = c(1, 2, 3))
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
```
