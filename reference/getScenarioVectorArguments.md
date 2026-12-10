# Identify Scenario Vector Arguments

Describes which arguments a planning or simulation function can use to
calculate multiple scenarios in a single call.

## Usage

``` r
getScenarioVectorArguments(object, overrides = list())
```

## Arguments

- object:

  A `ParameterSet` object.

- overrides:

  Named list of constructor inputs to consider in place of those in the
  object.

## Value

A list with `status`, `constructor`, `scenarioVectors`,
`structuralVectors`, `scenarioContainers`, and `maxSimultaneousVectors`.
Objects without registered rules have status `"unsupported"`.

## Details

Scenario vectors describe alternative planning situations. Structural
vectors describe settings such as group standard deviations or accrual
intervals. Simulation scenario containers describe scenarios using
matrices, lists, or structured survival objects. They are reported
separately from atomic vectors. The registered planning functions are
batched along one scenario argument per call. The normal constructor
validation applies to the actual values.

## Examples

``` r
getScenarioVectorArguments(getSampleSizeMeans())
#> $status
#> [1] "supported"
#> 
#> $constructor
#> [1] "getSampleSizeMeans"
#> 
#> $scenarioVectors
#> [1] "alternative"
#> 
#> $structuralVectors
#> [1] "stDev"
#> 
#> $scenarioContainers
#> character(0)
#> 
#> $maxSimultaneousVectors
#> [1] 1
#> 
```
