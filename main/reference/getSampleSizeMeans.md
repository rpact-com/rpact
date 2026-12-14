# Get Sample Size Means

Returns the sample size for testing means in one or two samples.

## Usage

``` r
getSampleSizeMeans(
  design = NULL,
  ...,
  groups = 2L,
  normalApproximation = FALSE,
  meanRatio = FALSE,
  thetaH0 = ifelse(meanRatio, 1, 0),
  alternative = seq(0.2, 1, 0.2),
  stDev = 1,
  directionUpper = NA,
  allocationRatioPlanned = NA_real_,
  varianceMethod = "auto"
)
```

## Arguments

- design:

  The trial design. If no trial design is specified, a fixed sample size
  design is used. In this case, Type I error rate `alpha`, Type II error
  rate `beta`, `twoSidedPower`, and `sided` can be directly entered as
  argument where necessary.

- ...:

  Ensures that all arguments (starting from the "...") are to be named
  and that a warning will be displayed if unknown arguments are passed.

- groups:

  The number of treatment groups (1 or 2), default is `2`.

- normalApproximation:

  The type of computation of the p-values. If `TRUE`, the variance is
  assumed to be known, default is `FALSE`, i.e., the calculations are
  performed with the t distribution.

- meanRatio:

  If `TRUE`, the sample size for one-sided testing of H0:
  `mu1 / mu2 = thetaH0` is calculated, default is `FALSE`.

- thetaH0:

  The null hypothesis value, default is `0` for general estimates, the
  normal case, and the binary case, it is `1` for the survival case
  (testing the hazard ratio).  
    
  For non-inferiority designs, `thetaH0` is the non-inferiority bound.
  That is, in case of (one-sided) testing of

  - *general estimates*: a value on the scale of the supplied estimates
    can be specified.

  - *means*: a value `!= 0` (or a value `!= 1` for testing the mean
    ratio) can be specified.

  - *rates*: a value `!= 0` (or a value `!= 1` for testing the risk
    ratio `pi1 / pi2`) can be specified.

  - *survival data*: a bound for testing H0:
    `hazard ratio = thetaH0 != 1` can be specified.

  - *count data*: a bound for testing H0:
    `lambda1 / lambda2 = thetaH0 != 1` can be specified.

  For testing a rate in one sample, a value `thetaH0` in (0, 1) has to
  be specified for defining the null hypothesis H0: `pi = thetaH0`.

- alternative:

  The alternative hypothesis value for testing means. This can be a
  vector of assumed alternatives, default is `seq(0, 1, 0.2)` (power
  calculations) or `seq(0.2, 1, 0.2)` (sample size calculations).

- stDev:

  The standard deviation under which the sample size or power
  calculation is performed, default is `1`. For two-armed trials, it is
  allowed to specify the standard deviations separately, i.e., as vector
  with two elements. If `meanRatio = TRUE` is specified, `stDev` defines
  the coefficient of variation `sigma / mu2`.

- directionUpper:

  Logical. Specifies the direction of the alternative, only applicable
  for one-sided testing; `TRUE` means that larger values of the test
  statistics yield smaller p-values. The default is `TRUE` for means,
  rates, and count data, and `FALSE` for survival data (power
  calculations, simulations, and analyses). In sample size calculations,
  the direction is derived from the specified alternative; a specified
  `directionUpper` must agree with it.

- allocationRatioPlanned:

  The planned allocation ratio `n1 / n2` for a two treatment groups
  design, default is `1`. If `allocationRatioPlanned = 0` is entered,
  the optimal allocation ratio yielding the smallest overall sample size
  is determined.

- varianceMethod:

  Variance method for two-sample t plans. The default `"auto"` preserves
  the existing design-specific choice. Use `"welch"` for separate group
  variance estimates, including when planned standard deviations are
  equal, or `"pooled"` to pool the observed variances. Unequal planned
  standard deviations are supported in one-sided power calculations for
  fixed and two- to ten-stage inverse normal designs, in inverse normal
  simulations with fixed or adaptive cohorts, and in fixed or group
  sequential simulations with fixed cohorts.

## Value

Returns a
[`TrialDesignPlan`](https://docs.rpact.org/main/reference/TrialDesignPlan.md)
object. The following generics (R generic functions) are available for
this result object:

- [`names()`](https://docs.rpact.org/main/reference/names.FieldSet.md)
  to obtain the field names,

- [`print()`](https://docs.rpact.org/main/reference/print.FieldSet.md)
  to print the object,

- [`summary()`](https://docs.rpact.org/main/reference/summary.TrialDesignSet.md)
  to display a summary of the object,

- [`plot()`](https://docs.rpact.org/main/reference/plot.TrialDesignPlan.md)
  to plot the object,

- [`as.data.frame()`](https://docs.rpact.org/main/reference/as.data.frame.TrialDesignPlan.md)
  to coerce the object to a
  [`data.frame`](https://rdrr.io/r/base/data.frame.html),

- [`as.matrix()`](https://docs.rpact.org/main/reference/as.matrix.FieldSet.md)
  to coerce the object to a
  [`matrix`](https://rdrr.io/r/base/matrix.html).

## Details

At given design the function calculates the stage-wise and maximum
sample size for testing means. In a two treatment groups design,
additionally, an allocation ratio = `n1 / n2` can be specified where
`n1` and `n2` are the number of subjects in the two treatment groups. A
null hypothesis value thetaH0 != 0 for testing the difference of two
means or thetaH0 != 1 for testing the ratio of two means can be
specified. Critical bounds and stopping for futility bounds are provided
at the effect scale (mean, mean difference, or mean ratio, respectively)
for each sample size calculation separately.

With normal approximation, one-sided designs with manual, non-binding
futility can specify limits on the treatment-effect or null-centered
effect-estimate scale. For each alternative, the calculation finds the
continuous maximum sample size attaining the design power (minimum 1).
With two to ten analyses, if an active limit exceeds the planning effect
in the rejection direction, the plan reports the smallest admissible
total sample size and all target-power intervals for each alternative in
`targetPowerIntervals`. Endpoints are continuous. Power within `1e-10`
of the target at an extremum is treated as a contact. Rounding a sample
size can take it outside the interval. With more than ten analyses the
active limits must not exceed the planning effect in the rejection
direction. Two groups require a fixed positive allocation ratio. Each
column of `futilityBoundsZValueScale` corresponds to one alternative, in
input order. Expected sample sizes under the null, intermediate and
alternative effects use the same stopping rule.

With unknown variance, one-sample means, two-sample mean differences and
mean ratios with fixed positive allocation support null futility
boundaries at all active interim analyses: `thetaH0` on
`treatmentEffect`, or zero on `effectEstimate`. The continuous sample
size is determined separately for each alternative using the t-adjusted
drift from
[`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md).
For inverse normal designs, the selected `treatmentEffectConversion` is
applied at each candidate sample size. Stagewise conversion requires
valid degrees of freedom in every contributing stage. The first active
analysis must have positive residual degrees of freedom and, with two
groups, at least one planned subject per group. Unequal planned standard
deviations use Welch degrees of freedom and require strictly more than
one planned subject in each group at the first active analysis. If the
target is already attained there, the plan returns a numerically
admissible sample size just inside the open lower limit for Welch plans,
or the admissible limit otherwise. With two to ten analyses and no
delayed information, one-sample means, two-sample mean differences and
mean ratios support signed directed futility effects. For nonpositive
limits with an active negative limit, an infinite upper endpoint denotes
attainment for all larger sample sizes. For each alternative the plan
returns the smallest admissible sample size and all continuous
target-power intervals. Crossing brackets are resolved to a relative
sample size width of at most `1e-7`. A numerical resolution error is
reported when the search cannot separate crossings (for example near a
tangency).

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

Other sample size functions:
[`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md),
[`getSampleSizeRates()`](https://docs.rpact.org/main/reference/getSampleSizeRates.md),
[`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Calculate sample sizes in a fixed sample size parallel group design 
# with allocation ratio \code{n1 / n2 = 2} for a range of 
# alternative values 1, ..., 5 with assumed standard deviation = 3.5; 
# two-sided alpha = 0.05, power 1 - beta = 90%:
getSampleSizeMeans(alpha = 0.05, beta = 0.1, sided = 2, groups = 2, 
    alternative = seq(1, 5, 1), stDev = 3.5, allocationRatioPlanned = 2)

# Calculate sample sizes in a three-stage Pocock paired comparison design testing 
# H0: mu = 2 for a range of alternative values 3,4,5 with assumed standard 
# deviation = 3.5; one-sided alpha = 0.05, power 1 - beta = 90%:
getSampleSizeMeans(getDesignGroupSequential(typeOfDesign = "P", alpha = 0.05, 
    sided = 1, beta = 0.1), groups = 1, thetaH0 = 2, 
    alternative = seq(3, 5, 1), stDev = 3.5)
    
# Calculate sample sizes in a three-stage Pocock two-armed design testing 
# H0: mu = 2 for a range of alternative values 3,4,5 with assumed standard 
# deviations = 3 and 4, respectively, in the two groups of observations; 
# one-sided alpha = 0.05, power 1 - beta = 90%:
getSampleSizeMeans(getDesignGroupSequential(typeOfDesign = "P", alpha = 0.05, 
    sided = 1, beta = 0.1), groups = 2,
    alternative = seq(3, 5, 1), stDev = c(3, 4))
} # }
```
