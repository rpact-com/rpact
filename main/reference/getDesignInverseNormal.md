# Get Design Inverse Normal

Provides adjusted boundaries and defines a group sequential design for
its use in the inverse normal combination test.

## Usage

``` r
getDesignInverseNormal(
  ...,
  kMax = NA_integer_,
  alpha = NA_real_,
  beta = NA_real_,
  sided = 1L,
  informationRates = NA_real_,
  futilityBounds = NA_real_,
  typeOfDesign = c("OF", "P", "WT", "PT", "HP", "WToptimum", "asP", "asOF", "asKD",
    "asHSD", "asUser", "noEarlyEfficacy"),
  deltaWT = NA_real_,
  deltaPT1 = NA_real_,
  deltaPT0 = NA_real_,
  optimizationCriterion = c("ASNH1", "ASNIFH1", "ASNsum"),
  gammaA = NA_real_,
  typeBetaSpending = c("none", "bsP", "bsOF", "bsKD", "bsHSD", "bsUser"),
  userAlphaSpending = NA_real_,
  userBetaSpending = NA_real_,
  efficacyStops = NA,
  futilityStops = NA,
  gammaB = NA_real_,
  bindingFutility = NA,
  futilityBoundsScale = c("zValue", "pValue", "reverseCondPower", "condPowerAtObserved",
    "predictivePower", "treatmentEffect", "effectEstimate"),
  directionUpper = NA,
  betaAdjustment = NA,
  constantBoundsHP = 3,
  twoSidedPower = NA,
  tolerance = 1e-08,
  power = NA_real_,
  treatmentEffectConversion = c("cumulative", "stagewise")
)
```

## Arguments

- ...:

  Ensures that all arguments (starting from the "...") are to be named
  and that a warning will be displayed if unknown arguments are passed.

- kMax:

  The maximum number of stages `K`. Must be a positive integer of length
  1 (default value is `3`). The maximum selectable `kMax` is `20` for
  group sequential or inverse normal and `6` for Fisher combination test
  designs.

- alpha:

  The significance level alpha, default is `0.025`. Must be a positive
  numeric of length 1.

- beta:

  Type II error rate, necessary for providing sample size calculations
  (e.g.,
  [`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md)),
  beta spending function designs, or optimum designs, default is `0.20`.
  Must be a positive numeric of length 1.

- sided:

  Is the alternative one-sided (`1`) or two-sided (`2`), default is `1`.
  Must be a positive integer of length 1.

- informationRates:

  The information rates t_1, ..., t_kMax (that must be fixed prior to
  the trial), default is `(1:kMax) / kMax`. For the weighted inverse
  normal design, the weights are derived through w_1 = sqrt(t_1), and
  w_k = sqrt(t_k - t\_(k-1)). For the weighted Fisher's combination
  test, the weights (scales) are w_k = sqrt((t_k - t\_(k-1)) / t_1) (see
  the documentation).

- futilityBounds:

  The futility bounds, defined on the scale defined by
  `futilityBoundsScale`. (numeric vector of length `kMax - 1`). The
  returned design retains the supplied scale and values. Use
  `design$futilityBoundsZValue` for the operative Z boundaries.
  Automatically generated boundaries use the Z scale.

- typeOfDesign:

  The type of design. Type of design is one of the following: O'Brien &
  Fleming (`"OF"`), Pocock (`"P"`), Wang & Tsiatis Delta class (`"WT"`),
  Pampallona & Tsiatis (`"PT"`), Haybittle & Peto ("HP"), Optimum design
  within Wang & Tsiatis class (`"WToptimum"`), O'Brien & Fleming type
  alpha spending (`"asOF"`), Pocock type alpha spending (`"asP"`), Kim &
  DeMets alpha spending (`"asKD"`), Hwang, Shi & DeCani alpha spending
  (`"asHSD"`), user defined alpha spending (`"asUser"`), no early
  efficacy stop (`"noEarlyEfficacy"`), default is `"OF"`.

- deltaWT:

  Delta for Wang & Tsiatis Delta class. Required for
  `typeOfDesign = "WT"`.

- deltaPT1:

  Delta1 for Pampallona & Tsiatis class rejecting H0 boundaries.
  Required (together with `deltaPT0`) for `typeOfDesign = "PT"`.

- deltaPT0:

  Delta0 for Pampallona & Tsiatis class rejecting H1 boundaries.
  Required (together with `deltaPT1`) for `typeOfDesign = "PT"`.

- optimizationCriterion:

  Optimization criterion for optimum design within Wang & Tsiatis class
  (`"ASNH1"`, `"ASNIFH1"`, `"ASNsum"`), default is `"ASNH1"`, see
  details.

- gammaA:

  Parameter for alpha spending function. Required for
  `typeOfDesign = "asKD"` (validated range `[0.4, 8]`) and
  `typeOfDesign = "asHSD"`.

- typeBetaSpending:

  Type of beta spending. Type of of beta spending is one of the
  following: O'Brien & Fleming type beta spending, Pocock type beta
  spending, Kim & DeMets beta spending, Hwang, Shi & DeCani beta
  spending, user defined beta spending (`"bsOF"`, `"bsP"`, `"bsKD"`,
  `"bsHSD"`, `"bsUser"`, default is `"none"`).

- userAlphaSpending:

  The user defined alpha spending. Numeric vector of length `kMax`
  containing the cumulative alpha-spending (Type I error rate) up to
  each interim stage: `0 <= alpha_1 <= ... <= alpha_K <= alpha`.

- userBetaSpending:

  The user defined beta spending. Vector of length `kMax` containing the
  cumulative beta-spending up to each interim stage.

- efficacyStops:

  Logical vector of length `kMax - 1` indicating efficacy stops. Default
  is `NA`.

- futilityStops:

  Logical vector of length `kMax - 1` indicating futility stops. Default
  is `NA`.

- gammaB:

  Parameter for beta spending function. Required for
  `typeBetaSpending = "bsKD"` (validated range `[0.4, 8]`) and
  `typeBetaSpending = "bsHSD"`.

- bindingFutility:

  Logical. If `bindingFutility = TRUE` is specified the calculation of
  the critical values is affected by the futility bounds and the
  futility threshold is binding in the sense that the study must be
  stopped if the futility condition was reached (default is `FALSE`).

- futilityBoundsScale:

  Character. The scale of the futility bounds. Must be one of
  `"zValue"`, `"pValue"`, `"reverseCondPower"`, `"condPowerAtObserved"`,
  `"predictivePower"`, `"treatmentEffect"`, or `"effectEstimate"`. The
  last two scales require manual, non-binding futility in a one-sided
  design. Their Z boundaries are calculated by
  [`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md),
  [`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md),
  [`getSampleSizeRates()`](https://docs.rpact.org/main/reference/getSampleSizeRates.md),
  and
  [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
  (all three sample size functions support nonmonotone rules with two to
  ten analyses; positive directed limits are supported in one-sample,
  pooled two-sample and Welch t plans with two to ten analyses, and
  rates require normal approximation),
  [`getPowerRates()`](https://docs.rpact.org/main/reference/getPowerRates.md),
  [`getPowerSurvival()`](https://docs.rpact.org/main/reference/getPowerSurvival.md),
  [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md),
  [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md),
  or
  [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md)
  using the plan assumptions. Default is `"zValue"`.

- directionUpper:

  Logical. Specifies the direction of the alternative, only applicable
  for one-sided testing; `TRUE` means that larger values of the test
  statistics yield smaller p-values. The default is `TRUE` for means,
  rates, and count data, and `FALSE` for survival data (power
  calculations, simulations, and analyses). In sample size calculations,
  the direction is derived from the specified alternative; a specified
  `directionUpper` must agree with it.

- betaAdjustment:

  For two-sided beta spending designs, if `betaAdjustement = TRUE` a
  linear adjustment of the beta spending values is performed if an
  overlapping of decision regions for futility stopping at earlier
  stages occurs, otherwise no adjustment is performed (default is
  `TRUE`).

- constantBoundsHP:

  The constant bounds up to stage `kMax - 1` for the Haybittle & Peto
  design (default is `3`).

- twoSidedPower:

  For two-sided testing, if `twoSidedPower = TRUE` is specified the
  sample size calculation is performed by considering both tails of the
  distribution. Default is `FALSE`, i.e., it is assumed that one tail
  probability is equal to 0 or the power should be directed to one
  part.#'

- tolerance:

  The numerical tolerance, default is `1e-08`.

- power:

  Nominal target power, an alternative to `beta`, defined as `1 - beta`.
  Must be a single numeric value strictly between 0 and 1. If both are
  supplied, `abs(beta + power - 1) <= 1e-12` is required and the
  supplied `beta` is retained. The usual restrictions on `beta` and its
  relationship to `alpha` still apply. The default `NA_real_` leaves the
  existing `beta` default or derivation from user-defined beta spending
  unchanged. This scalar input does not replace the returned
  `design$power`: that field can contain cumulative rejection
  probabilities by stage, whose final value need not equal the nominal
  target, particularly for two-sided designs when only one rejection
  tail is counted.

- treatmentEffectConversion:

  Conversion of futility bounds for means with unknown variance. The
  default, `"cumulative"`, transforms the treatment effect using the
  cumulative sample size and degrees of freedom at the analysis. With
  `"stagewise"`, the same treatment effect at that analysis is
  standardized separately for each contributing stage, transformed from
  Student t to Z, and combined with the inverse normal design weights.
  Null-centered effect estimates use the Wald transformation under
  either setting.

## Value

Returns a
[`TrialDesign`](https://docs.rpact.org/main/reference/TrialDesign.md)
object. The following generics (R generic functions) are available for
this result object:

- [`names()`](https://docs.rpact.org/main/reference/names.FieldSet.md)
  to obtain the field names,

- [`print()`](https://docs.rpact.org/main/reference/print.FieldSet.md)
  to print the object,

- [`summary()`](https://docs.rpact.org/main/reference/summary.ParameterSet.md)
  to display a summary of the object,

- [`plot()`](https://docs.rpact.org/main/reference/plot.TrialDesign.md)
  to plot the object,

- [`as.data.frame()`](https://docs.rpact.org/main/reference/as.data.frame.TrialDesign.md)
  to coerce the object to a
  [`data.frame`](https://rdrr.io/r/base/data.frame.html),

- [`as.matrix()`](https://docs.rpact.org/main/reference/as.matrix.FieldSet.md)
  to coerce the object to a
  [`matrix`](https://rdrr.io/r/base/matrix.html).

## Details

Depending on `typeOfDesign` some parameters are specified, others not.
For example, only if `typeOfDesign` `"asHSD"` is selected, `gammaA`
needs to be specified.

If an alpha spending approach was specified (`"asOF"`, `"asP"`,
`"asKD"`, `"asHSD"`, or `"asUser"`) additionally a beta spending
function can be specified to produce futility bounds.

For optimum designs, `"ASNH1"` minimizes the expected sample size under
H1, `"ASNIFH1"` minimizes the sum of the maximum sample and the expected
sample size under H1, and `"ASNsum"` minimizes the sum of the maximum
sample size, the expected sample size under a value midway H0 and H1,
and the expected sample size under H1.

## How to get help for generic functions

Click on the link of a generic in the list above to go directly to the
help documentation of the `rpact` specific implementation of the
generic. Note that you can use the R function
[`methods`](https://rdrr.io/r/utils/methods.html) to get all the methods
of a generic and to identify the object specific name of it, e.g., use
`methods("plot")` to get all the methods for the `plot` generic. There
you can find, e.g., `plot.AnalysisResults` and obtain the specific help
documentation linked above by typing
[`?plot.AnalysisResults`](https://docs.rpact.org/main/reference/plot.AnalysisResults.md).

## See also

[`getDesignSet()`](https://docs.rpact.org/main/reference/getDesignSet.md)
for creating a set of designs to compare different designs.

Other design functions:
[`getDesignCharacteristics()`](https://docs.rpact.org/main/reference/getDesignCharacteristics.md),
[`getDesignConditionalDunnett()`](https://docs.rpact.org/main/reference/getDesignConditionalDunnett.md),
[`getDesignFisher()`](https://docs.rpact.org/main/reference/getDesignFisher.md),
[`getDesignFixed()`](https://docs.rpact.org/main/reference/getDesignFixed.md),
[`getDesignGroupSequential()`](https://docs.rpact.org/main/reference/getDesignGroupSequential.md),
[`getGroupSequentialProbabilities()`](https://docs.rpact.org/main/reference/getGroupSequentialProbabilities.md),
[`getPowerAndAverageSampleNumber()`](https://docs.rpact.org/main/reference/getPowerAndAverageSampleNumber.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Calculate two-sided critical values for a four-stage 
# Wang & Tsiatis design with Delta = 0.25 at level alpha = 0.05
getDesignInverseNormal(kMax = 4, alpha = 0.05, sided = 2, 
    typeOfDesign = "WT", deltaWT = 0.25) 

# Defines a two-stage design at one-sided alpha = 0.025 with provision of early stopping  
# if the one-sided p-value exceeds 0.5 at interim and no early stopping for efficacy. 
# The futility bound is non-binding.
getDesignInverseNormal(kMax = 2, typeOfDesign = "noEarlyEfficacy", futilityBounds = 0)  

# Calculate one-sided critical values and binding futility bounds for a three-stage 
# design with alpha- and beta-spending functions according to Kim & DeMets with gamma = 2.5
# (planned informationRates as specified, default alpha = 0.025 and beta = 0.2)
getDesignInverseNormal(kMax = 3, informationRates = c(0.3, 0.75, 1), 
    typeOfDesign = "asKD", gammaA = 2.5, typeBetaSpending = "bsKD", 
    gammaB = 2.5, bindingFutility = TRUE)
} # } 
```
