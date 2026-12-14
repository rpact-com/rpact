# Get Sample Size Rates

Returns the sample size for testing rates in one or two samples.

## Usage

``` r
getSampleSizeRates(
  design = NULL,
  ...,
  groups = 2L,
  normalApproximation = TRUE,
  conservative = TRUE,
  riskRatio = FALSE,
  thetaH0 = ifelse(riskRatio, 1, 0),
  pi1 = NA_real_,
  pi2 = NA_real_,
  directionUpper = NA,
  allocationRatioPlanned = NA_real_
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

  If `FALSE`, the sample size for the case of one treatment group is
  calculated exactly using the binomial distribution, default is `TRUE`.

- conservative:

  For the case of one treatment group and `normalApproximation = FALSE`,
  if `TRUE`, the sample size is calculated such that for larger sample
  size than the calculated, the power is larger than 1 - beta, for
  `conservative = FALSE`, the minimum sample size, for which power
  exceeds 1 - beta is calculated, default is `TRUE`.

- riskRatio:

  If `TRUE`, the sample size for one-sided testing of H0:
  `pi1 / pi2 = thetaH0` is calculated, default is `FALSE`.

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

- pi1:

  A numeric value or vector that represents the assumed probability in
  the active treatment group if two treatment groups are considered, or
  the alternative probability for a one treatment group design, default
  is `seq(0.2, 0.5, 0.1)` (power calculations and simulations) or
  `seq(0.4, 0.6, 0.1)` (sample size calculations).

- pi2:

  A numeric value that represents the assumed probability in the
  reference group if two treatment groups are considered, default is
  `0.2`.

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
sample size for testing rates. In a two treatment groups design,
additionally, an allocation ratio = `n1 / n2` can be specified where
`n1` and `n2` are the number of subjects in the two treatment groups. If
a null hypothesis value thetaH0 != 0 for testing the difference of two
rates or thetaH0 != 1 for testing the risk ratio is specified, the
sample size formula according to Farrington & Manning (Statistics in
Medicine, 1990) is used. Critical bounds and stopping for futility
bounds are provided at the effect scale (rate, rate difference, or rate
ratio, respectively) for each sample size calculation separately. For
the two-sample case, the calculation here is performed at fixed pi2 as
given as argument in the function. With normal approximation and
one-sided, non-binding futility on the `treatmentEffect` or
`effectEstimate` scale, the sample size is solved separately for each
`pi1`. With two to ten analyses, a nonmonotone rule returns the smallest
admissible continuous total sample size for each rate and all intervals
attaining target power in `targetPowerIntervals`. With more than ten
analyses the rule must be monotone. Two groups require a fixed positive
allocation ratio. Columns of `futilityBoundsZValueScale` contain the
interim Z limits at the corresponding sample sizes. For a one-sided,
one-sample group sequential design or an inverse normal design with two
to ten stages with non-binding futility on either effect scale,
`normalApproximation = FALSE` and `conservative = FALSE` search integer
total sample sizes in ascending order for each alternative. Cumulative
sizes are `round(N * informationRates)`; each stage must add at least
one subject. The first admissible size attaining at least `1 - beta`
under the exact binomial test is returned. Inverse normal designs
combine the exact p-values of the independent cohorts using the original
design weights. Set the positive integer option
`rpact.exactRatesSearchLimit` to change the inclusive search limit
(default 1000 subjects). If any alternative has no admissible solution
within this limit, the calculation raises an error. For a fully searched
finite design range the message reports the supplied futility bounds and
scale, and the highest attainable power per unsuccessful alternative
(power at the design maximum for conservative planning). For group
sequential and two- to ten-stage inverse normal designs,
`conservative = TRUE` returns `targetPowerIntervals` with the smallest
total maintaining target power at every larger admissible total for each
alternative. A positive active directed futility bound gives a finite
design maximum. Rounded cohorts can leave gaps in the admissible totals.
With nonpositive or disabled interim limits, the upper endpoint is `Inf`
and `upperAtDesignLimit` is false. For group sequential designs,
one-sided Hoeffding bounds use cumulative counts. For inverse normal
designs they use the independent cohort counts. With multiple interim
analyses, lower bounds on the rounded cohort sizes certify every larger
admissible total even if an interior cohort shrinks. Sufficiently large
local Z scores clear interim futility and their weighted sum exceeds the
final efficacy boundary. For four or more inverse normal stages,
Bernoulli concentration bounds can tighten the cohort requirements.
During the backward search, rounding weighted scores down gives a lower
bound on power. Candidates not certified by this bound and all reported
powers use exact binomial probabilities. From a total certifying all
larger sizes, or the finite design maximum, exact binomial power
determines the minimum by backward search. The search limit must cover
the finite design maximum or an admissible certified starting total for
every alternative. An insufficient limit raises an error even if a
solution exists.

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
[`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md),
[`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Calculate the stage-wise sample sizes, maximum sample sizes, and the optimum 
# allocation ratios for a range of pi1 values when testing 
# H0: pi1 - pi2 = -0.1 within a two-stage O'Brien & Fleming design;
# alpha = 0.05 one-sided, power 1 - beta = 90%:
getSampleSizeRates(getDesignGroupSequential(kMax = 2, alpha = 0.05,  
    beta = 0.1), groups = 2, thetaH0 = -0.1, pi1 = seq(0.4, 0.55, 0.025), 
    pi2 = 0.4, allocationRatioPlanned = 0)

# Calculate the stage-wise sample sizes, maximum sample sizes, and the optimum 
# allocation ratios for a range of pi1 values when testing 
# H0: pi1 / pi2 = 0.80 within a three-stage O'Brien & Fleming design;
# alpha = 0.025 one-sided, power 1 - beta = 90%:
getSampleSizeRates(getDesignGroupSequential(kMax = 3, alpha = 0.025, 
    beta = 0.1), groups = 2, riskRatio = TRUE, thetaH0 = 0.80, 
    pi1 = seq(0.3, 0.5, 0.025), pi2 = 0.3, allocationRatioPlanned = 0)
} # }
```
