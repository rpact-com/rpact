# Trial Design Plan Means

Trial design plan for means.

## Details

This object cannot be created directly; use
[`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md)
with suitable arguments to create a design plan for a dataset of means.

## Fields

- `meanRatio`:

  Specifies if the sample size for one-sided testing of H0:
  `mu1/mu2 = thetaH0` has been calculated. Is a single logical value.

- `thetaH0`:

  The difference or assumed effect under H0. Is a single numeric value.

- `varianceMethod`:

  Requested variance method for two-sample t plans. The default `"auto"`
  retains the design-specific choice. Explicit `"welch"` uses separate
  group variances even with equal planned standard deviations. Explicit
  `"pooled"` supports unequal planned standard deviations in one-sided
  fixed and two- to ten-stage inverse normal power plans. It also
  supports unequal standard deviations in inverse normal simulations
  with fixed or adaptive cohorts and in fixed or group sequential
  simulations with fixed cohorts. Is a single character value.

- `normalApproximation`:

  Describes if a normal approximation was used when calculating
  p-values. Default for means is `FALSE` and `TRUE` for rates and hazard
  ratio. Is a single logical value.

- `alternative`:

  The alternative hypothesis value(s) for testing means. Is a numeric
  vector.

- `stDev`:

  The standard deviation used for sample size and power calculation. Is
  a single numeric value.

- `groups`:

  The group numbers. Is a numeric vector.

- `allocationRatioPlanned`:

  The planned allocation ratio (`n1 / n2`) for the groups. For multi-arm
  designs, it is the allocation ratio relating the active arm(s) to the
  control. Is a single positive numeric value.

- `optimumAllocationRatio`:

  The allocation ratio that is optimum with respect to the overall
  sample size at given power. Is a single logical value.

- `directionUpper`:

  Specifies the direction of the alternative, only applicable for
  one-sided testing. Default is `TRUE` which means that larger values of
  the test statistics yield smaller p-values. Is a single logical value.

- `effect`:

  The effect for randomly creating normally distributed responses. Is a
  numeric vector of length `kMax`.

- `overallReject`:

  The overall rejection probability. Is a numeric vector.

- `rejectPerStage`:

  The probability to reject a hypothesis per stage of the trial. Is a
  numeric matrix.

- `futilityStop`:

  In simulation results data set: indicates whether trial is stopped for
  futility or not.

- `futilityPerStage`:

  The per-stage probabilities of stopping the trial for futility. Is a
  numeric matrix.

- `earlyStop`:

  The probability to stopping the trial either for efficacy or futility.
  Is a numeric vector.

- `expectedNumberOfSubjects`:

  The expected number of subjects under specified alternative.

- `nFixed`:

  The sample size in a fixed (one-stage) design. Is a positive numeric
  vector.

- `nFixed1`:

  The sample size in treatment arm 1 in a fixed (one-stage) design. Is a
  positive numeric vector.

- `nFixed2`:

  The sample size in treatment arm 2 in a fixed (one-stage) design. Is a
  positive numeric vector.

- `informationRates`:

  The information rates (that must be fixed prior to the trial), default
  is `(1:kMax) / kMax`. Is a numeric vector of length `kMax` containing
  values between 0 and 1.

- `maxNumberOfSubjects`:

  The maximum number of subjects for power calculations. Is a numeric
  vector.

- `maxNumberOfSubjects1`:

  The maximum number of subjects in treatment arm 1. Is a numeric
  vector.

- `maxNumberOfSubjects2`:

  The maximum number of subjects in treatment arm 2. Is a numeric
  vector.

- `numberOfSubjects`:

  In simulation results data set: The number of subjects under
  consideration when the interim analysis takes place.

- `numberOfSubjects1`:

  In simulation results data set: The number of subjects under
  consideration in treatment arm 1 when the interim analysis takes
  place.

- `numberOfSubjects2`:

  In simulation results data set: The number of subjects under
  consideration in treatment arm 2 when the interim analysis takes
  place.

- `expectedNumberOfSubjectsH0`:

  The expected number of subjects under H0. Is a numeric vector.

- `expectedNumberOfSubjectsH01`:

  The expected number of subjects under a value between H0 and H1. Is a
  numeric vector.

- `expectedNumberOfSubjectsH1`:

  The expected number of subjects under H1. Is a numeric vector.

- `criticalValuesEffectScale`:

  The critical values for each stage of the trial on the effect size
  scale.

- `criticalValuesEffectScaleLower`:

  The lower critical values for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `criticalValuesEffectScaleUpper`:

  The upper critical values for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `criticalValuesPValueScale`:

  The critical values for each stage of the trial on the p-value scale.

- `futilityBoundsEffectScale`:

  The futility bounds for each stage of the trial on the effect size
  scale. Is a numeric matrix.

- `futilityBoundsEffectScaleLower`:

  The lower futility bounds for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `futilityBoundsEffectScaleUpper`:

  The upper futility bounds for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `futilityBoundsPValueScale`:

  The futility bounds for each stage of the trial on the p-value scale.
  Is a numeric matrix.

- `futilityBoundsZValueScale`:

  Operative interim Z boundaries in the direction of rejection,
  calculated from planned Fisher information. A matrix with one row per
  interim analysis and one column shared by all alternatives in a power
  calculation or simulation. In a sample size plan, each column
  corresponds to the sample size (means) or event count (survival)
  determined for that alternative, in input order. NULL for bounds
  determined in the design.

- `targetPowerIntervals`:

  For means and rates, target-power intervals from the continuous
  nonmonotone search contain continuous total sample sizes. For
  conservative exact one-sample rates planning, each row gives the
  terminal range of admissible integer totals attaining target power for
  that alternative. Each row gives the one-based scenario, alternative
  (pi1 for rates), lower and upper total sample sizes, and
  upperAtDesignLimit indicating a finite admissibility limit. NULL when
  neither search applies.
