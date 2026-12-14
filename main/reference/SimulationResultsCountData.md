# Class for Simulation Results Count Data

A class for simulation results count data.

## Details

Use
[`getSimulationCounts()`](https://docs.rpact.org/main/reference/getSimulationCounts.md)
to create an object of this type.

## Fields

- `accrualIntensity`:

  The absolute accrual intensities. Is a numeric vector of length
  `kMax`.

- `accrualTime`:

  The assumed accrual time intervals for the study. Is a numeric vector.

- `allocationRatioPlanned`:

  The planned allocation ratio (`n1 / n2`) for the groups. For multi-arm
  designs, it is the allocation ratio relating the active arm(s) to the
  control. Is a single positive numeric value.

- `calcSubjectsFunction`:

  Reserved for sample size recalculation. Count simulations use a fixed
  recruitment schedule and leave this field NULL.

- `conditionalPower`:

  The conditional power at each stage of the trial. Is a single numeric
  value between 0 and 1.

- `directionUpper`:

  Specifies the direction of the alternative, only applicable for
  one-sided testing. Default is `TRUE` which means that larger values of
  the test statistics yield smaller p-values. Is a single logical value.

- `earlyStop`:

  The probability to stopping the trial either for efficacy or futility.
  Is a numeric vector.

- `expectedNumberOfSubjects`:

  The expected number of subjects under specified alternative.

- `fixedExposureTime`:

  If specified, the fixed time of exposure per subject for count data Is
  a numeric vector.

- `followUpTime`:

  The assumed follow-up time for the study. Is a single numeric value.

- `futilityBoundsZValueScale`:

  Directed interim Z limits calculated at the planned calendar times
  using individual exposure under the specified recruitment and
  follow-up schedule. Rows are interim analyses. Treatment-effect limits
  have one shared column when the control rate is shared.
  Effect-estimate limits have one column per rate scenario in input
  order. NULL for bounds determined in the design.

- `futilityPerStage`:

  The per-stage probabilities of stopping the trial for futility. Is a
  numeric matrix.

- `futilityStop`:

  Overall probability of stopping for futility in each rate scenario.
  NULL for a single analysis.

- `groups`:

  The group numbers. Is a numeric vector.

- `iterations`:

  The number of iterations used for simulations. Is a single numeric
  value representing a whole number.

- `lambda`:

  A numeric value or vector that represents the assumed rate of a
  homogeneous Poisson process in the pooled treatment groups Is a
  numeric vector.

- `lambda1`:

  Assumed treatment event rates per unit of exposure in scenario order.
  Can be NA when rates are specified through the pooled rate and rate
  ratio.

- `lambda2`:

  Assumed control event rates per unit of exposure. Can be NA when rates
  are specified through the pooled rate and rate ratio.

- `maxNumberOfIterations`:

  The number of simulation iterations. Is a single numeric value
  representing a whole number.

- `maxNumberOfSubjects`:

  Planned total number of subjects across both groups, specified
  directly or derived from recruitment.

- `numberOfSubjects1`:

  Planned number of subjects in the treatment group.

- `numberOfSubjects2`:

  Planned number of subjects in the control group.

- `numberOfSubjects`:

  Mean cumulative number of subjects among iterations reaching each
  analysis. Rows are stages and columns are scenarios, with NA for an
  unreached stage. For a single analysis this is the planned total.

- `overallReject`:

  The overall rejection probability. Is a numeric vector.

- `overdispersion`:

  A numeric value that represents the assumed overdispersion of the
  negative binomial distribution Is a numeric vector.

- `plannedCalendarTime`:

  Planned calendar times of sequential analyses, measured from the start
  of recruitment. By default NA for a single analysis.

- `rejectPerStage`:

  The probability to reject a hypothesis per stage of the trial. Is a
  numeric matrix.

- `sampleSizes`:

  The sample sizes for each group and stage. Is a numeric vector of
  length number of stages times number of groups containing whole
  numbers.

- `seed`:

  The seed used for random number generation. Is a single numeric value.

- `thetaH0`:

  The difference or assumed effect under H0. Is a single numeric value.

- `theta`:

  Treatment-to-control event rate ratio for each scenario, supplied
  directly or derived from the group rates.
