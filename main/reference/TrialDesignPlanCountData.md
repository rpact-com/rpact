# Trial Design Plan Count Data

Trial design plan for count data.

## Details

This object cannot be created directly; use
[`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md)
with suitable arguments to create a design plan for a dataset of rates.

## Fields

- `thetaH0`:

  The difference or assumed effect under H0. Is a single numeric value.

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

- `lambda1`:

  The assumed hazard rate in the treatment group. Is a numeric vector of
  length `kMax`.

- `lambda2`:

  The assumed hazard rate in the reference group. Is a single numeric
  value.

- `lambda`:

  A numeric value or vector that represents the assumed rate of a
  homogeneous Poisson process in the pooled treatment groups Is a
  numeric vector.

- `theta`:

  A vector of standardized effect sizes (theta values). Is a numeric
  vector.

- `nFixed`:

  The sample size in a fixed (one-stage) design. Is a positive numeric
  vector.

- `nFixed1`:

  The sample size in treatment arm 1 in a fixed (one-stage) design. Is a
  positive numeric vector.

- `nFixed2`:

  The sample size in treatment arm 2 in a fixed (one-stage) design. Is a
  positive numeric vector.

- `maxNumberOfSubjects`:

  The maximum number of subjects for power calculations. Is a numeric
  vector.

- `maxNumberOfSubjects1`:

  The maximum number of subjects in treatment arm 1. Is a numeric
  vector.

- `maxNumberOfSubjects2`:

  The maximum number of subjects in treatment arm 2. Is a numeric
  vector.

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

- `overdispersion`:

  A numeric value that represents the assumed overdispersion of the
  negative binomial distribution Is a numeric vector.

- `fixedExposureTime`:

  If specified, the fixed time of exposure per subject for count data Is
  a numeric vector.

- `accrualTime`:

  The assumed accrual time intervals for the study. Is a numeric vector.

- `accrualIntensity`:

  The absolute accrual intensities. Is a numeric vector of length
  `kMax`.

- `followUpTime`:

  The assumed follow-up time for the study. Is a single numeric value.

- `calendarTime`:

  The calendar time Is a numeric vector.

- `studyDuration`:

  The study duration for specified effect size. Is a positive numeric
  vector.

- `studyTime`:

  The study time Is a numeric vector.

- `numberOfSubjects`:

  In simulation results data set: The number of subjects under
  consideration when the interim analysis takes place.

- `expectedNumberOfSubjectsH1`:

  The expected number of subjects under H1. Is a numeric vector.

- `informationOverStages`:

  The information over stages Is a numeric vector.

- `expectedInformationH0`:

  The expected information under H0 Is a numeric vector.

- `expectedInformationH01`:

  The expected information under H0/H1 Is a numeric vector.

- `expectedInformationH1`:

  The expected information under H1 Is a numeric vector.

- `maxInformation`:

  The maximum information. Is a single numeric value representing a
  whole number.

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

- `expectedStudyDurationH1`:

  The expected study duration under H1 Is a numeric vector.

- `futilityBoundsEffectScale`:

  The futility bounds for each stage of the trial on the effect size
  scale. Is a numeric matrix.

- `futilityBoundsEffectScaleLower`:

  The lower futility bounds for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `futilityBoundsEffectScaleUpper`:

  The upper futility bounds for each stage of the trial on the effect
  size scale. Is a numeric matrix.

- `targetPowerBlockIntervals`:

  Data frame of whole allocation blocks attaining target power for count
  sample size plans with two to ten analyses, uniform accrual and fixed
  follow-up after accrual. Each row gives the one-based input scenario,
  treatment rate (alternative), inclusive firstBlock and lastBlock, and
  their total sample sizes lower and upper. Only whole blocks within the
  range are eligible. An infinite lastBlock and upper denote all
  subsequent blocks. NULL when this search does not apply.

- `targetPowerIntervals`:

  Continuous total sample size intervals attaining target power for
  fixed-exposure count plans with two to ten analyses. Each row gives
  the input scenario index, treatment rate (lambda1), lower and upper
  total sample sizes, and upperAtDesignLimit indicating an upper
  endpoint at the admissibility limit. A scenario can have several
  intervals, including intervals with no whole allocation block. Equal
  endpoints denote a point within numerical power tolerance. NULL unless
  a scenario requires the nonmonotone search.

- `futilityBoundsZValueScale`:

  Directed interim Z boundaries for count-data power calculations with
  fixed exposure duration or variable exposure based on accrual and
  follow-up. In power calculations, each row represents an interim
  analysis. A rate-ratio limit has one shared column and a directed
  log-effect limit has one column per planning alternative. In
  whole-block sample size calculations on either scale, each column
  gives the interim limits at the selected whole-block sample size for
  that alternative, in input order. NULL when the bounds are determined
  in the design.

- `futilityBoundsPValueScale`:

  The futility bounds for each stage of the trial on the p-value scale.
  Is a numeric matrix.
