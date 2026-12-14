# Identify Scenario Vector Arguments

Identifies scenario and structural vector arguments for registered trial
design, planning, and simulation constructors.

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
intervals. For trial designs, structural vectors describe the analyses
within one design, for example through information rates or
stage-specific stopping rules. The registered trial design constructors
have no scenario vector arguments. Simulation scenario containers
describe scenarios using matrices, lists, or structured survival
objects. They are reported separately from atomic vectors. The
registered planning functions are batched along one scenario argument
per call. The normal constructor validation applies to the actual
values.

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
getScenarioVectorArguments(getDesignGroupSequential(kMax = 2))
#> $status
#> [1] "supported"
#> 
#> $constructor
#> [1] "getDesignGroupSequential"
#> 
#> $scenarioVectors
#> character(0)
#> 
#> $structuralVectors
#> [1] "informationRates"   "futilityBounds"     "userAlphaSpending" 
#> [4] "userBetaSpending"   "efficacyStops"      "futilityStops"     
#> [7] "delayedInformation"
#> 
#> $scenarioContainers
#> character(0)
#> 
#> $maxSimultaneousVectors
#> [1] 0
#> 
```
