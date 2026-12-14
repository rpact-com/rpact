# Changelog

## rpact 5.1.0

### New features

- [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md),
  [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md),
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md),
  and
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
  now support user-defined null hypothesis values through `thetaH0`,
  enabling non-inferiority simulations. Defaults are `0` for mean and
  rate differences and `1` for hazard ratios. Test statistics,
  conditional power, and sample size or event number recalculations
  account for the specified null value.

- [`getDesignFixed()`](https://docs.rpact.org/main/reference/getDesignFixed.md),
  [`getDesignGroupSequential()`](https://docs.rpact.org/main/reference/getDesignGroupSequential.md),
  and
  [`getDesignInverseNormal()`](https://docs.rpact.org/main/reference/getDesignInverseNormal.md)
  now accept `power` as an alternative to `beta`, with
  `power = 1 - beta`. Consistent double specifications are accepted. The
  existing meaning of the returned `design$power` is unchanged.

- [`compare()`](https://docs.rpact.org/main/reference/compare.md) and
  [`add()`](https://docs.rpact.org/main/reference/add.md) can now
  calculate variants of a trial design plan from named arguments or a
  named list. By default, a single variant is compared with the original
  plan, while multiple variants replace it. Use `includeMaster` to
  override this behavior. For example,
  `getSampleSizeMeans(alternative = 1) |> compare(stDev = 2)` compares
  the original plan with one recalculated variant. Use `combine = TRUE`
  to calculate all distinct combinations of the supplied values.
  Compatible scenarios are grouped in one plan using native vector
  arguments. Set `useVectorArguments = FALSE` to retain one plan per
  scenario.
  [`getScenarioVectorArguments()`](https://docs.rpact.org/main/reference/getScenarioVectorArguments.md)
  describes which constructor inputs support this optimization. It also
  reports scenario inputs for the exported simulation constructors and
  structural vectors, such as information rates, for trial design
  constructors. Survival plan variants retain recruitment inputs and can
  vary `accountForObservationTimes` for sample size calculations. Count
  plans can switch from two rates to `theta` with `lambda` or `lambda2`,
  or from `theta` and any of `lambda`, `lambda1`, or `lambda2` to two
  explicit rates.

- [`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md),
  [`compare()`](https://docs.rpact.org/main/reference/compare.md), and
  [`add()`](https://docs.rpact.org/main/reference/add.md) support
  existing
  [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
  results, retaining observed stages and arm or population coordinates.
  Use named arguments such as `thetaH0` and `stage` in
  [`compare()`](https://docs.rpact.org/main/reference/compare.md) or
  [`add()`](https://docs.rpact.org/main/reference/add.md) to recalculate
  variants from the original analysis inputs. These comparison functions
  also accept completed stage results, datasets, and closed combination
  or conditional Dunnett test results, preserving their stage, group,
  population, or hypothesis coordinates. Named `thetaH0` and `stage`
  variants also work for results from
  [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md),
  which records the stage used for recalculation even when it was
  inferred from the data and design.

- **Futility bounds in group sequential and inverse normal designs.**
  Designs now retain supplied bounds on their input scale in
  `futilityBounds`. Read `futilityBoundsScale` to identify that scale
  and `futilityBoundsZValue` to obtain the operative Z boundaries. In
  scripts that used `design$futilityBounds` as Z values in rpact 5.0.0,
  use `design$futilityBoundsZValue`. For example, a supplied p-value now
  remains a p-value in `futilityBounds`. One-sided designs with manual,
  non-binding futility also accept treatment-effect limits and
  null-centered effect-estimate limits.

  Pass a power or sample size plan as `design` to
  [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
  or
  [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md)
  to apply its interim Z boundaries. Specify `scenario` if the planned
  boundaries or directions differ across scenarios. Non-binding
  conditional rejection probabilities can also be obtained from stage
  results using the design alone.

  Design errors for violations of the required 0.01 separation from
  efficacy on the Z scale identify every affected interim analysis and
  show both boundaries. For `pValue`, `reverseCondPower`,
  `condPowerAtObserved`, and `predictivePower` input, they also show the
  supplied value at each affected analysis. For either effect scale, the
  constructor identifies the selected scale and each conflicting design
  argument and value. Fixed power and simulation plans report each
  affected interim analysis and scenario, including the supplied
  treatment effect or effect estimate, the converted Z boundary, and the
  signed efficacy boundary.

  - **Sample size**
    - **Means.** With monotone limits,
      `getSampleSizeMeans(normalApproximation = TRUE)` solves for target
      power separately for each alternative and returns the
      corresponding interim Z boundaries. With two to ten analyses and
      nonmonotone limits, it returns the smallest admissible sample size
      and all continuous target-power intervals per alternative in
      `targetPowerIntervals`. With unknown variance, one-sample means,
      two-sample mean differences, and two-sample mean ratios with equal
      or unequal planned standard deviations support active limits at
      the null on either effect scale. The calculation uses t-adjusted
      power at each candidate sample size. With two to ten analyses,
      one-sample t plans and two-sample pooled and Welch t plans for
      differences and ratios also support signed limits and return all
      numerically resolved target-power intervals, including open-ended
      intervals for exclusively nonpositive directed limits.
    - **Rates.**
      [`getSampleSizeRates()`](https://docs.rpact.org/main/reference/getSampleSizeRates.md)
      solves for each alternative rate using the variance correction
      from
      [`getPowerRates()`](https://docs.rpact.org/main/reference/getPowerRates.md).
      With normal approximation and two to ten analyses, it supports
      nonmonotone limits and returns the smallest admissible sample size
      and all continuous target-power intervals per alternative in
      `targetPowerIntervals`. If effect-scale limits restrict admissible
      sample sizes, the continuation-region diagnostic gives the input
      bounds and scale, the rate scenario, and the limiting interim
      analysis with its signed Z boundaries.
    - **Exact rates.** For group sequential and two- to ten-stage
      inverse normal designs with futility on either effect scale,
      `getSampleSizeRates(conservative = FALSE)` returns the first
      admissible integer total attaining target power for each
      alternative within a configurable search limit. Conservative
      planning with a positive active directed futility bound returns
      the smallest total maintaining target power through the finite
      design maximum. With nonpositive or disabled interim limits, it
      certifies target power for all sufficiently large totals and
      returns the smallest total maintaining target power over the
      open-ended admissible range. If an exact plan misses target power,
      the diagnostic reports the input bounds and scale and the affected
      alternatives. It also indicates whether the full design range was
      searched or the configured limit ended the search.
    - **Survival.**
      [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
      solves for the required event count at each alternative hazard
      ratio before calculating sample sizes and analysis times. With two
      to ten analyses and nonmonotone limits, it returns the smallest
      admissible event count and all continuous target-power intervals
      per alternative in `targetPowerIntervals`.
  - **Power**
    - **Means.**
      [`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md)
      calculates `futilityBoundsZValueScale` from planned Fisher
      information at each interim. With unknown variance, one-sample
      means, two-sample mean differences, and two-sample mean ratios
      support t-transformed treatment-effect limits and Wald
      effect-estimate limits. With unequal planned standard deviations,
      treatment-effect limits use stage-specific Welch–Satterthwaite
      degrees of freedom. For mean ratios, both the boundary
      transformation and the power drift weight the control variance
      contribution by the squared null ratio. The weighting can also
      change analytical power with explicit Z boundaries in two-sample
      Welch plans with unequal standard deviations and a null ratio
      other than one. The shared t-power calculation bounds the
      noncentral t failure probability in the extreme tail.
    - **Two-sample t methods.**
      [`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md),
      [`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md),
      and
      [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md)
      accept `varianceMethod`. The default `"auto"` preserves the
      previous method selection. Use `"welch"` to select Welch even with
      equal planned standard deviations, or `"pooled"` to select a
      pooled t test. With unequal standard deviations, one-sided fixed
      and two- to ten-stage inverse normal power plans support explicit
      pooling. They integrate the pooled test distribution for each
      alternative and calculate the actual null rejection probability.
      For inverse normal means with unknown variance, sample size,
      power, and simulation support cumulative (default) or stagewise
      treatment-effect conversion.
      [`getFutilityBounds()`](https://docs.rpact.org/main/reference/getFutilityBounds.md)
      offers the same choice.
    - **Rates.**
      [`getPowerRates()`](https://docs.rpact.org/main/reference/getPowerRates.md)
      supports both scales and uses scenario-specific Z boundaries when
      information depends on the alternative rate. One-sided, one-sample
      group sequential and two- to ten-stage inverse normal plans
      support exact binomial power at fixed stage sizes on both scales.
      Inverse normal power combines exact p-values from the independent
      cohorts observed at each analysis. Exact one-sample rate power and
      sample size calculations preserve the central binomial p-value of
      0.5 for odd stage sizes under a null rate of 0.5, keeping its
      comparison with a zero futility boundary consistent.
    - **Survival.**
      [`getPowerSurvival()`](https://docs.rpact.org/main/reference/getPowerSurvival.md)
      converts hazard-ratio and null-centered log-effect limits using
      planned event counts and allocation.
  - **Simulation**
    - **Means.**
      [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md)
      uses planned interim information to convert both scales with
      normal approximation and in group sequential and inverse normal
      one-sample, pooled two-sample, and Welch t simulations with fixed
      sample sizes and allocation. Pooled and Welch two-sample
      mean-ratio simulations support both scales with fixed stage sizes
      or adaptive inverse normal sample size reassessment, including
      cumulative and stagewise treatment-effect conversion in inverse
      normal designs. Inverse normal two-sample t simulations also
      support prespecified cohort-specific allocation ratios. With
      inverse normal sample size reassessment, both scales use the
      cohort sizes selected on each path for normal and t-test
      simulations.
      [`getData()`](https://docs.rpact.org/main/reference/getData.md)
      reports the directed boundary at each reached interim in
      `futilityBoundZValue`.
    - **Explicit pooling with unequal standard deviations.**
      [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md)
      supports fixed cohorts and adaptive inverse normal cohort sizes.
      Each adaptive interim boundary uses the group sizes reached on
      that path. The simulation samples each group with its own standard
      deviation and pools the observed residual sums of squares.
      Treatment-effect limits use the expected pooled variance, while
      Wald effect-estimate limits use group-specific variances. The
      draws can differ from the rpact 5.0.0 pooled simulation even with
      the same seed.
    - **Welch simulation and reproducibility.** With
      `getSimulationMeans(normalApproximation = FALSE)` and unequal
      planned `stDev`, Welch simulations draw group means and variances
      separately to calculate the statistic and its degrees of freedom.
      This also applies to mean differences and mean ratios with
      explicit Z boundaries in group sequential designs with fixed
      cohort sizes and a constant allocation ratio, and in inverse
      normal designs with fixed or reassessed cohort sizes, including
      cohort-specific allocation ratios. With the same seed and Z
      boundaries, interim decisions, estimated power, and expected
      sample size can differ. A different interim result can also change
      the next cohort size under reassessment. Use
      `varianceMethod = "legacy"` to reproduce the rpact 5.0.0
      two-sample t simulation with design-resolved futility bounds.
    - **Rates.**
      [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md)
      converts both scales and applies the resulting Z bounds to each
      rate scenario. Adaptive inverse normal simulations recalculate the
      limits from the realized group sizes on each path, including for
      supported exact tests.
    - **Survival.**
      [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md)
      uses planned events and allocation to convert both scales for
      every simulated hazard ratio. With inverse normal event
      reassessment, both scales use the observed event increments on
      each simulation path.
    - **Multi-arm and enrichment means.** Inverse normal multi-arm
      simulations calibrate a common intersection-test boundary on
      either scale using one active arm and the shared control. With
      sample size reassessment, each path uses its realized cohort sizes
      and reports the applied Z boundary at each reached interim.
      Inverse normal enrichment simulations with fixed stage sizes
      calibrate both scales to the planned full population and retain
      those Z boundaries after population selection. With reassessment,
      they use the realized cohort sizes and the original
      full-population reference variance.
    - **Multi-arm and enrichment rates.** Multi-arm simulations with
      fixed or reassessed stage sizes use weighted Farrington–Manning
      scores for rate-difference limits and the scenario reference rate
      in `piMaxVector` for Wald effect-estimate limits. Enrichment
      simulations with fixed or reassessed stage sizes use
      prevalence-weighted full-population rates, with a common
      treatment-effect limit or scenario-specific Wald effect-estimate
      limits.
    - **Multi-arm and enrichment survival.** With fixed event counts,
      multi-arm simulations use the planned share of events in the last
      active arm and the shared control to calculate one
      intersection-test boundary per stage and scenario on either scale.
      With reassessment, they use the event increments for the
      highest-index retained arm and the shared control on each path.
      Enrichment simulations with fixed targets calibrate both scales to
      the planned full-population events and allocation before
      selection. With reassessment, they combine the path-specific event
      increments across disjoint retained subsets and report one Z
      boundary per reached interim. The patient-wise C++ engine in
      [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
      applies the directed Z boundary for p-value input. Equivalent
      p-value and explicit Z limits give identical decisions with the
      same seed.
    - **Event reassessment callbacks.** In inverse normal
      [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md),
      a supplied `calcEventsFunction` sets the next cumulative event
      target even when `conditionalPower` is omitted. Minimum and
      maximum event increments are optional. In patient-wise
      [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
      and
      [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md),
      the callback likewise sets the next event target when
      `conditionalPower` is omitted. Under those settings, rpact 5.0.0
      used the planned target in
      [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md)
      and could retain it after evaluating the callback in the two
      patient-wise engines. If the callback returns a different target,
      event counts, stopping decisions, and rejection probabilities can
      differ with the same seed.
  - **Counts**
    - **Sample size.** With fixed individual exposure and monotone
      limits on either effect scale,
      [`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md)
      finds the smallest whole allocation block count attaining target
      power for each rate scenario. With two to ten analyses and
      nonmonotone limits, it reports all continuous target-power
      intervals and selects the smallest feasible whole-block sample
      size across those intervals.
    - **Sample size with accrual and follow-up.** With constant or
      piecewise constant accrual intensity and specified accrual times,
      [`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md)
      finds the earliest final analysis at or after the end of
      recruitment that attains target power for each rate scenario on
      either scale. With two to ten analyses and variable exposure based
      on accrual and follow-up, it returns all runs of whole allocation
      blocks attaining target power in `targetPowerBlockIntervals` and
      selects the smallest feasible sample size per rate scenario.
    - **Power.**
      [`getPowerCounts()`](https://docs.rpact.org/main/reference/getPowerCounts.md)
      converts rate-ratio and directed log-effect limits for Poisson and
      negative-binomial scenarios with fixed exposure or variable
      exposure based on accrual and follow-up. With fixed exposure, it
      also accepts a recruitment schedule (`accrualTime` and
      `accrualIntensity`) to determine sample size on either scale. When
      a mean rate (`lambda`) and multiple rate ratios (`theta`) are
      supplied, sample size and power plans on either scale derive
      separate treatment and control rates for each ratio. With a fixed
      total sample size and uniform accrual duration, follow-up is
      determined separately for each scenario, including incomplete
      allocation blocks.
    - **Simulation.** Count-data simulations with fixed or variable
      exposure convert both scales using planned individual exposure at
      each interim calendar time.

### Improvements, issues, and changes

- Fixed [`summary()`](https://rdrr.io/r/base/summary.html) for
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
  with a single simulation scenario. It now shows all available
  stage-wise values for the number of subjects, selected active arms,
  analysis time, and achieved conditional power.
- Fixed the sign of critical values and futility bounds in console and
  Markdown output from [`print()`](https://rdrr.io/r/base/print.html)
  and [`summary()`](https://rdrr.io/r/base/summary.html) for one-sided
  trial design plans and simulation results when
  `directionUpper = FALSE` is specified in the planning or simulation
  call and left unspecified in the design. In
  [`print()`](https://rdrr.io/r/base/print.html) output, default
  futility bounds on the z-value scale are displayed as `Inf` for a
  lower alternative and `-Inf` for an upper alternative. The design
  object is unchanged.
- Corrected treatment-effect-scale futility bounds for lower
  alternatives so that stages without a futility stopping rule do not
  report a finite boundary. Power summaries for means also omit these
  stage values in previously calculated plans.
- Fixed Markdown output for Fisher information. Both
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) now support
  Markdown tables by stage and planning situation. \<\<\<\<\<\<\< HEAD
- Trial comparison plot diagnostics now report the `category` and
  `group` candidates from
  [`getComparisonPlotParameters()`](https://docs.rpact.org/main/reference/getComparisonPlotParameters.md)
  in data-frame column order. Category suggestions list varying object
  identifiers first, followed by varying factor, character, and logical
  columns. Group suggestions use the same profile comparison as
  `as.data.frame(removeConstantParameters = TRUE)` for trial
  comparisons.
- Trial comparison plots draw lines only when at least one curve has two
  or more observations with both axis values available. Point-only plots
  still show legends for varying categories and groups.
- Fixed
  [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md)
  reconstruction of numeric sequences whose step size loses precision
  when printed. For example, code previously generated for
  `seq(0.35, 1, length.out = 10)` could reconstruct slightly different
  information rates and hence different integer stage sample sizes.
  Regenerate the code from the original object to reproduce its rates
  and sample sizes.
- Trial comparison plots recalculate 29 intermediate points for eligible
  comparisons with two values of a single continuous input, while
  marking the original values as points. Matching curve coordinates,
  such as stages, can provide automatic legends or be selected as
  categories or groups. Use `intermediateValues` to disable or require
  recalculation.
- Corrected the per-arm `conditionalPowerAchieved` column in multi-arm
  rate simulation data. Each reached stage now reports the conditional
  power calculated for it at the preceding interim within the same
  iteration. Comparisons with earlier per-arm data exports can therefore
  differ in this column even when the simulated decisions agree.
- In
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
  with the test-statistic-based engine
  (`simulationType = "testStatisticBased"`) and
  `intersectionTest = "SpiessensDebois"`, the subgroup/full-population
  correlation now reflects their respective stage event counts. The
  previous calculation used a correlation of one even when the subgroup
  contributed only a fraction of the events. Consequently, the same seed
  and boundaries can give different adjusted test decisions, rejection
  probabilities and expected event counts, including for fixed event
  targets.
- Trial comparison plots combine drawing warnings for missing or
  out-of-range points and lines into one diagnostic.
- Standard errors, warnings, and console messages wrap at the console
  width. Preformatted text and text passed to custom condition factories
  retain their existing formatting.
- In
  [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md),
  inactive interim Z boundaries are now passed to the stopping rule as
  missing. Previously an exact one-sided p-value of 1, for example,
  could trigger a futility stop against the default internal value of
  -6. Simulations affected by these stops can give different results
  with the same seed.
- With variable exposure and a specified whole-number sample size,
  [`getPowerCounts()`](https://docs.rpact.org/main/reference/getPowerCounts.md)
  now truncates the final allocation block at the requested total.
  Previously, when the planned group sizes were fractional, both
  recruitment sequences were rounded up, so an extra subject could
  contribute information. Power and effect-scale Z boundaries can
  therefore differ for these plans.
- [`getSampleSizeRates()`](https://docs.rpact.org/main/reference/getSampleSizeRates.md)
  and
  [`getPowerRates()`](https://docs.rpact.org/main/reference/getPowerRates.md)
  identify incompatible planning settings, report the affected scenarios
  for undefined risk ratios or sample size alternatives equal to the
  null, and distinguish missing sample sizes from invalid allocation
  ratios. Exact power diagnostics show rounded cumulative sample sizes
  and identify every analysis with an empty cohort. These diagnostics
  retain the public function name in structured error metadata only.
- Fixed two-sided confidence intervals for general estimates. For
  designs with multiple looks, group sequential tests require cumulative
  estimates and standard errors (`cumEst`, `cumSe`, and optional
  `cumDf`), and inverse normal and Fisher combination tests require
  stage-wise inputs (`est`, `se`, and optional `df`). Fixed single-look
  designs accept either form. Omitting degrees of freedom uses the
  normal reference distribution. Overall results and observed
  information rates for general estimates require cumulative input. For
  group sequential and inverse normal designs, final intervals and
  median-unbiased estimates use stage-wise ordering at the stopping
  look.

## rpact 5.0.0

CRAN release: 2026-11-16

### New features

- The new function
  [`getDesignFixed()`](https://docs.rpact.org/main/reference/getDesignFixed.md)
  can be used to create a fixed (single-stage) trial design. This
  convenience wrapper constructs an object of class `TrialDesignFixed`
  with `kMax = 1`.
- [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
  and
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
  now support patient-wise survival simulations in addition to the
  existing test-statistic-based simulation approach. The new argument
  `simulationType` can be used to choose between the new C++
  implementation (`"patientWise"`), the previous test-statistic-based
  approach (`"testStatisticBased"`), and a basic R reference
  implementation (`"patientWiseBasic"`) intended for validation and
  testing. The default `"auto"` setting selects the appropriate
  simulation approach based on the specified arguments. Patient-wise
  simulation enables scenarios based on individual patient accrual,
  event, censoring, dropout, and maximum-subject constraints while
  preserving the previous test-statistic-based workflow for existing use
  cases. Survival planning reports derived `expectedDropoutProportion1`
  and `expectedDropoutProportion2` at each interim and final planned
  analysis time, accounting for competing events and deterministic
  planned accrual. Patient-wise two-arm, multi-arm, and enrichment
  simulations report `observedDropoutProportion1` and
  `observedDropoutProportion2` by stage, averaging replication-specific
  proportions among replications contributing at that stage. Stopped
  trials and discontinued groups do not contribute to later stages.
  Outputs retain stage and scenario dimensions, with an additional
  active-arm or population dimension where applicable. When both input
  dropout rates are zero, the proportions remain in the result object
  but are omitted from print and summary output. The accompanying
  stage-wise `dropoutObservationTime1` and `dropoutObservationTime2`
  remain available in result objects and are no longer displayed. These
  outputs differ from input dropout probabilities and are unavailable
  for test-statistic-based simulations.
- The new functions
  [`getPiecewiseSurvivalTimeMultiArm()`](https://docs.rpact.org/main/reference/getPiecewiseSurvivalTimeMultiArm.md)
  and
  [`getPiecewiseSurvivalTimeEnrichment()`](https://docs.rpact.org/main/reference/getPiecewiseSurvivalTimeEnrichment.md)
  define piecewise exponential survival distributions for patient-wise
  multi-arm and enrichment simulations. They support interval-specific
  hazard ratios and multiple named simulation situations, with a common
  control-hazard profile across treatment arms for multi-arm designs and
  subgroup-specific control hazards for enrichment designs. Control and
  treatment hazards can alternatively be specified through exponential
  medians for each interval using `medianControl` (multi-arm),
  `medianControls` (enrichment), and `medianTreatments`; these interval
  parameters are not the medians of the complete piecewise survival
  distributions. The new helper
  [`getPiecewiseHazardRatioArray()`](https://docs.rpact.org/main/reference/getPiecewiseHazardRatioArray.md)
  combines group-by-interval hazard-ratio matrices into an array of
  simulation situations. The resulting survival specifications support
  console and Markdown output, data-frame and matrix conversion, and
  R-code reconstruction with
  [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md).
- [`getDataset()`](https://docs.rpact.org/main/reference/getDataset.md)
  now supports datasets of general, endpoint-independent estimates
  through the new `DatasetGeneral` class. Stage-wise estimates and
  standard errors can be provided using `est` and `se`; degrees of
  freedom (`df`) are optional and default internally to `Inf`,
  corresponding to a normal approximation.
- rpact options can now be configured through environment variables,
  which is useful for reproducible scripts, CI jobs, validation runs,
  and shared project profiles; see the new vignette [Hidden rpact
  Features: Options and Environment
  Variables](https://www.rpact.org/vignettes/utilities/rpact_hidden_features/).
- Optimized the display of `criticalValues` and `futilityBounds` for
  designs with `directionUpper = FALSE`. If the direction of the
  alternative is already specified when creating a design, e.g., with
  `getDesignGroupSequential(directionUpper = FALSE)`, the boundaries are
  now shown in the correct direction, typically as negative values. This
  also applies to futility bounds generated for beta-spending designs.
- The new function
  [`getFisherInformation()`](https://docs.rpact.org/main/reference/getFisherInformation.md)
  can be used to calculate cumulative or stage-wise Fisher information
  at selected planned analyses for a design plan or simulation results
  object for means, rates, survival, or count data endpoints. Its typed
  output can be passed directly to
  [`getFutilityBounds()`](https://docs.rpact.org/main/reference/getFutilityBounds.md),
  which validates that cumulative or stage-wise information is used as
  required by the requested conversion. Complete multi-stage and
  multi-situation output can be piped into
  [`getFutilityBounds()`](https://docs.rpact.org/main/reference/getFutilityBounds.md);
  the calculation is then carried out separately for every interim stage
  and planning situation. The print methods identify the target scale,
  information type, requested analysis stages and, where applicable, the
  planning situations represented by the values. Trial design plans and
  simulation results can also be piped directly into
  [`getFutilityBounds()`](https://docs.rpact.org/main/reference/getFutilityBounds.md);
  the required Fisher information and its cumulative or stage-wise type
  are then determined internally from the requested target scale.
- For survival endpoints, the default value of `directionUpper` has
  changed from `TRUE` to `FALSE`. Accordingly, the default event rates
  have been adjusted to provide meaningful examples for an alternative
  in the lower direction: `pi2` (and `piControl`) now defaults to `0.5`,
  while the sample size default for `pi1` is now `c(0.1, 0.2, 0.3)`; the
  power and simulation default for `pi1` remains `seq(0.2, 0.5, 0.1)`.
  One-sided power calculations and simulations issue a warning if
  `directionUpper` is not specified explicitly, making users aware of
  the changed default. No warning is issued for sample size calculations
  because the `directionUpper` argument has only been added to these
  functions in this version. For sample size calculations, the direction
  is always derived from the specified alternative; the argument is
  provided solely to validate that this derived direction is consistent
  with a `directionUpper` value that may already have been set in the
  design.
- Added
  [`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md)
  and the R6 `TrialComparison` class for comparing designs, design
  characteristics, sample size and power calculations, and simulations.
  Named or unnamed objects, nested lists, and existing comparisons can
  be combined, extended with
  [`add()`](https://docs.rpact.org/main/reference/add.md), and edited
  with [`delete()`](https://docs.rpact.org/main/reference/delete.md);
  [`getObjects()`](https://docs.rpact.org/main/reference/getObjects.md),
  [`fetch()`](https://docs.rpact.org/main/reference/fetch.ParameterSet.md),
  `$`, and `[[` provide access to the contained objects. Duplicate names
  are rejected. Compact print and summary output presents shared and
  differing parameter profiles using descriptive object labels,
  context-specific captions, and titles, with display limits for large
  comparisons. Full data-frame conversion, Markdown output, and R-code
  reconstruction are supported, including stage coordinates for fixed
  designs and robust numeric type inference. The
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) of a
  `TrialComparison` result supports multiple category columns and y
  parameters, with automatic or explicit left/right axis assignment
  through `yAxisSide`.
  [`getComparisonPlotParameters()`](https://docs.rpact.org/main/reference/getComparisonPlotParameters.md)
  previews selections, axis transformations, and diagnostic messages.
  Comparison axes use context-specific parameter captions for both
  single and multiple y parameters. Comparison legends use object-aware
  titles and adaptive category/parameter layouts, with measured
  wrapping, independent positions, and font reductions limited to ten
  percent. With an explicit x axis, single-point objects of the same
  type, endpoint, and calculation target connect at distinct finite x
  values even when other inputs vary. Category and group legends with
  only one observed level are hidden without changing line grouping;
  constant categories and groups leave colours available for the y
  parameters, with matching legend colours. Automatic legend placement
  (`legendPosition = "auto"`) is the default across all rpact plots with
  legends, while manual positions and legacy `NA` behavior remain
  available. Comparison operations and package testing provide
  structured errors through the central error helpers, preserving worker
  failure details.
  [`compare()`](https://docs.rpact.org/main/reference/compare.md) starts
  a trial comparison from supported planning objects and extends an
  existing `TrialComparison` by reference, supporting pipelines such as
  `design |> compare(plan1) |> compare(plan2)`. Trial comparison data
  frames support `digits`, `ceilingEnabled`, and
  `removeVariableParameters` for numeric formatting and shared profiles.
  Numeric values remain numeric and complete, including scalar standard
  deviations across stages and scenario vectors with
  `includeAllParameters = TRUE`. Additional vector and array components
  are exported on indexed rows, without truncation or artificial
  Cartesian products. Unresolvable type or dimension conflicts warn and
  retain complete character representations by default; `strict = TRUE`
  raises a structured error instead. Transposed tables remain a
  presentation format. The `output` modes `"auto"`, `"html"`, and
  `"pdf"` retain data frames and render scrollable HTML or split LaTeX
  longtables automatically through knitr, without embedded report
  helpers.
- The `%vs%` operator combines trial planning objects, comparisons, and
  their summaries through
  [`getComparison()`](https://docs.rpact.org/main/reference/getComparison.md)
  and returns a comparison summary. It supports chaining and plotting
  with explicit axis selections. Comparison summaries can be converted
  directly with
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), using
  the underlying comparison and supporting the same conversion options.
- Comparison summaries wrap complete Console text by default and offer
  `textMode`, `width`, and `showAll` controls. All display limits and
  these controls can also be set through `RPACT_COMPARISON_SUMMARY_*`
  environment variables or `rpact.comparison.summary.*` options. Omitted
  content has actionable display hints; Markdown tables retain full
  text.

### Improvements, issues, and changes

- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  now supports parallel test execution on Windows, Linux, and macOS
  while retaining its HTML and PDF reports. The new `workers` argument
  defaults to automatic selection (available CPUs minus two, between one
  and 16); use `workers = 1` for serial execution. Local test scheduling
  priorities are respected, and the result includes the worker count and
  separate timings for unit tests, R basic package tests, and HTML/PDF
  rendering. On Windows,
  [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  uses parallel R processes with file-backed standard streams and result
  files to avoid the pipe-related access violation in R bug 19104.
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  now runs R basic package tests in a separate R process before starting
  parallel workers and isolates configuration writes per test process.
  Worker crashes preserve partial results and are explicitly reported as
  incomplete execution, with the expected test count from `META`, the
  full diagnostic log path, and a hint to retry with `workers = 1`.
  Partial reports cannot claim successful installation qualification.
- [`print()`](https://rdrr.io/r/base/print.html) of rpact result objects
  improved: Parameter listings now align their colon column using
  applicable parameter captions without a fixed four-character padding
  allowance. Technical summaries account separately for parameter type
  prefixes. Caption padding remains capped at 40 characters, and longer
  captions are retained in full.
- Repeated p-values are now unavailable (`NA` with a warning) for
  sequential designs with user-defined beta spending
  (`typeBetaSpending = "bsUser"`), for both binding and nonbinding
  futility. This avoids unreliable inversion results and C++ bounds
  warnings. The restriction also applies to multi-arm and enrichment
  analyses; other analysis results remain available.
- Replaced direct errors in comparison extraction, comparison plotting,
  and package testing with the central error helpers, providing specific
  error categories and structured diagnostic context while preserving
  worker failure details.
- Corrected Weibull hazard ratio conversions for `kappa != 1` in
  survival planning and simulation, including multi-arm and enrichment
  simulations. Lambda remains the inverse Weibull scale; the hazard
  ratio is `(lambda1 / lambda2)^kappa`. Exponential calculations
  (`kappa = 1`) are unchanged.
- Expanded the documentation of `typeOfSelection` for multi-arm and
  enrichment simulations, explaining all five selection rules, their
  interaction with adaptations and thresholds, and how to drop one worst
  arm at each interim using a custom selection function (issue
  [\#159](https://github.com/rpact-com/rpact/issues/159)).
- [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md)
  now removes duplicate precondition blocks while preserving complete
  user-defined function bodies and pipe chains.
- Issue [\#118](https://github.com/rpact-com/rpact/issues/118) fixed
- In
  [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md),
  the early stopping probability (“Early stop”) is now displayed
  stage-wise instead of overall
- In
  [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md),
  `numberOfSubjects1` and `numberOfSubjects2` are no longer shown in the
  print output (though still available in the result object), and
  `singleEventsPerStage` is now displayed.
- Improved naming of variables and class fields: in
  [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md),
  [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md),
  and
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md),
  the field `numberOfActiveArms` has been replaced by
  `numberOfSelectedArms`.
- Refactored error handling in plotting functions to use more specific
  internal error functions (`stopIllegalArgument`,
  `stopMissingArgument`) for clearer and more consistent error messages.
- Standardized and clarified function signatures for R6 class
  initializers and S3 methods, improving readability and
  maintainability. This includes consistent formatting and argument
  ordering across multiple classes
- [`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md):
  field ‘expectedStudyDurationH1’ in result object was replaced by
  ‘studyDuration’, i.e., ‘expectedStudyDurationH1’ is deprecated
- In all simulation raw data, the `armNumber` column was renamed to
  `activeArm`
- For consistency with other result objects, the `direction` field in
  [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md)
  result objects was renamed to `directionUpper`.
- Error and warning context now identifies diagnostic situations with
  stable IDs and factual metadata. Authored explanations and corrective
  instructions are maintained separately by consuming applications;
  ordinary condition messages remain unchanged.
- RPACT Cloud link changed to <https://demo.rpact.cloud>
- Several improvements and refactorings, focusing on enhanced error
  handling, improved naming conventions, and more consistent function
  signatures
- Several updates to the documentation

## rpact 4.4.0

CRAN release: 2026-03-04

### New features

- Extended
  [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  with additional options for report customization and metadata
  handling. A new argument `reportFileBaseName` allows explicit control
  over the base name of all generated report files.
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  now supports structured metadata via the new arguments `metaData` and
  `metaDataFile`. Users can either pass a named list of key–value pairs
  directly or provide an external text file in `KEY=VALUE` format. This
  metadata is included in the generated test reports and supports
  reproducible, auditable installation qualification and validation
  workflows.
- Added two internal utility functions,
  [`writeKeyValueFile()`](https://docs.rpact.org/main/reference/writeKeyValueFile.md)
  and
  [`readKeyValueFile()`](https://docs.rpact.org/main/reference/readKeyValueFile.md),
  for writing and reading human-editable key–value metadata files
  (`KEY=VALUE`, INI/.env-like format). These functions are implemented
  using base R only, support UTF-8 encoding, comments, and robust
  parsing, and are intended for use in regulated environments.
- The new key–value file utilities are used internally by
  [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  to support structured metadata handling via the `metaData` and
  `metaDataFile` arguments, enabling reproducible and auditable
  inclusion of environment- and system-specific information in
  installation qualification and validation reports.

### Improvements, issues, and changes

- Improved parameter defaulting and assignment logic.
- Used [`identical()`](https://rdrr.io/r/base/identical.html) for
  user-defined parameter checks.
- Enhanced warning messages for ignored parameters.
- Adjusted the calculation in
  [`getHazardRatioByPi()`](https://docs.rpact.org/main/reference/utilitiesForSurvivalTrials.md)
  to return the hazard ratio directly derived from the corresponding
  rate parameters, i.e., the hazard ratio is defined as `lambda1` /
  `lambda2`; the Weibull shape parameter `kappa` controls
  time-dependence only.
- Enhanced count data parameter validation logic
- Update version, citation handling, and references for rpact package
- Corrected calculation of `finalPValues` for two-sided group-sequential
  designs in specific edge cases (see issue
  [\#114](https://github.com/rpact-com/rpact/issues/114)).

## rpact 4.3.0

CRAN release: 2025-12-16

### New features

- The new function
  [`getFutilityBounds()`](https://docs.rpact.org/main/reference/getFutilityBounds.md)
  converts futility bounds between different scales such as z-value,
  p-value, conditional power, predictive power, reverse conditional
  power, and effect estimate.
- The new argument `futilityBoundsScale` in
  [`getDesignInverseNormal()`](https://docs.rpact.org/main/reference/getDesignInverseNormal.md)
  and
  [`getDesignGroupSequential()`](https://docs.rpact.org/main/reference/getDesignGroupSequential.md)
  allows specifying futility bounds directly on alternative scales
  (e.g. p-value), which are internally converted as needed.
- The new argument `alpha0Scale` in
  [`getDesignFisher()`](https://docs.rpact.org/main/reference/getDesignFisher.md)
  allows specifying alpha0 bounds directly on alternative scales, which
  are internally converted as needed.

### Improvements, issues, and changes

- Documentation for `maxNumberOfRawDatasetsPerStage` in survival
  clarified
- Issue [\#94](https://github.com/rpact-com/rpact/issues/94) fixed
- Issue [\#99](https://github.com/rpact-com/rpact/issues/99) fixed
- Testing improved, e.g., new helper function
  [`getTestLabel()`](https://docs.rpact.org/main/reference/getTestLabel.md)
  introduced
- Several minor improvements

## rpact 4.2.1

CRAN release: 2025-07-24

### New features

- `efficacyStops` and `futilityStops` parameter added (issue
  [\#88](https://github.com/rpact-com/rpact/issues/88))
- parameter `stdErrorEstimate` (`"pooled"` or `"unpooled"`) added for
  calculation of final confidence intervals in two-sample situation for
  rates
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  returns an `InstallationQualificationResult` object

### Improvements, issues, and changes

- Issue for conditional power calculation for group sequential designs
  in analysis tool fixed
- Recruitment times for count and survival data situation improved
  (issue [\#86](https://github.com/rpact-com/rpact/issues/86))
- Bug fix for
  [`getSimulationCounts()`](https://docs.rpact.org/main/reference/getSimulationCounts.md)
  (issue [\#84](https://github.com/rpact-com/rpact/issues/84))
- Minor improvements

## rpact 4.2.0

CRAN release: 2025-03-24

### New features

- For the functions
  [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md),
  [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md),
  and
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
  it is now possible to specify a parameter `doseLevels` to define the
  dose levels for a `linear` or `sigmoidEmax` dose-response relationship
  (see feature request
  [\#63](https://github.com/rpact-com/rpact/issues/63))
- Added support for unequal variances between two groups in
  [`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md),
  [`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md),
  and
  [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md)
  functions, see enhancement
  [\#70](https://github.com/rpact-com/rpact/issues/70)
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  produces a comprehensive installation qualification report in html and
  pdf format (see new vignette [Installation Qualification of
  rpact](https://www.rpact.org/vignettes/utilities/rpact_installation_qualification/))
- [`setupPackageTests()`](https://docs.rpact.org/main/reference/setupPackageTests.md)
  sets up the package tests by downloading the test files and copying
  them to the rpact installation directory
- [`saveOptions()`](https://docs.rpact.org/main/reference/saveOptions.md)
  saves the current `rpact` options to a configuration file
- [`resetOptions()`](https://docs.rpact.org/main/reference/resetOptions.md)
  resets the `rpact` options to their default values
- Argument `conservative` added to
  [`getSampleSizeRates()`](https://docs.rpact.org/main/reference/getSampleSizeRates.md)
  function, see enhancement
  [\#39](https://github.com/rpact-com/rpact/issues/39)
- Enable futility boundaries in *Boundaries p Values Scale plot* plot
  (type = 3) using
  `options("rpact.plot.show.futility.on.pvalue.scale" = TRUE)` or
  argument `showFutilityBounds = TRUE`, see enhancement
  [\#79](https://github.com/rpact-com/rpact/issues/79)
- Enable beta-spending in *Error Spending* plot (type = 4) using
  `options("rpact.plot.show.beta.spent" = TRUE)` or argument
  `showBetaSpent = TRUE`, see enhancement
  [\#80](https://github.com/rpact-com/rpact/issues/80). Furthermore,
  `options("rpact.plot.show.alpha.spent" = FALSE)` or argument
  `showAlphaSpent = FALSE` can be used to show only beta-spending in the
  plot
- [`getSampleSizeMeans()`](https://docs.rpact.org/main/reference/getSampleSizeMeans.md),
  [`getPowerMeans()`](https://docs.rpact.org/main/reference/getPowerMeans.md),
  [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md):
  For two-armed trials, it is allowed to specify the standard deviations
  (`stDev`) separately, i.e., as vector with two elements.

### Improvements, issues, and changes

- Issue for calculation of confidence intervals when using the
  conditional Dunnett test design
  ([`getDesignConditionalDunnett()`](https://docs.rpact.org/main/reference/getDesignConditionalDunnett.md))
  in analysis tool is fixed.
- The full set of unit tests for rpact is now stored in a private
  repository. Only members of the ‘RPACT User Group’ have access to the
  tests. For more information, please visit:
  [rpact.org/iq](https://www.rpact.org/vignettes/utilities/rpact_installation_qualification/)
  and [RPACT Connect](https://connect.rpact.app)
- Usage of `maxInformation` improved (see enhancement
  [\#65](https://github.com/rpact-com/rpact/issues/65))
- Line breaks in the output of
  [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md)
  improved (see [\#81](https://github.com/rpact-com/rpact/issues/81))
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md):
  additional warning details will be added to the test report if
  warnings exist\* Issue
  [\#61](https://github.com/rpact-com/rpact/issues/61) fixed
- Issue [\#68](https://github.com/rpact-com/rpact/issues/68) fixed
- Flexibility of function
  [`getPiecewiseSurvivalTime()`](https://docs.rpact.org/main/reference/getPiecewiseSurvivalTime.md)
  improved
- Simulation allows the case \#events = \#patients
- Test coverage improved
- Plot subtitles improved
- Warning message added for extreme choice of `informationRates`,
  `userAlphaSpending`, and `userBetaSpending`  
- Minor improvements

## rpact 4.1.0

CRAN release: 2024-09-27

### New features

- The new function
  [`getSimulationCounts()`](https://docs.rpact.org/main/reference/getSimulationCounts.md)
  can be used to perform power simulations for clinical trials with
  negative binomial distributed count data. The function returns the
  simulated power, stopping probabilities, conditional power, and
  expected sample size for testing mean rates for negative binomial
  distributed event numbers in the two treatment groups testing
  situation
- The functions
  [`getDesignGroupSequential()`](https://docs.rpact.org/main/reference/getDesignGroupSequential.md),
  [`getDesignInverseNormal()`](https://docs.rpact.org/main/reference/getDesignInverseNormal.md),
  and
  [`getDesignFisher()`](https://docs.rpact.org/main/reference/getDesignFisher.md)
  now support the argument `directionUpper` to specify the direction of
  the alternative for one-sided testing early at the design phase, see
  enhancement [\#26](https://github.com/rpact-com/rpact/issues/26)
- [`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md)
  and
  [`getPowerCounts()`](https://docs.rpact.org/main/reference/getPowerCounts.md)
  output boundary values also on the treatment effect scale, see
  enhancement [\#40](https://github.com/rpact-com/rpact/issues/40)
- The
  [`fetch()`](https://docs.rpact.org/main/reference/fetch.ParameterSet.md)
  and
  [`obtain()`](https://docs.rpact.org/main/reference/fetch.ParameterSet.md)
  functions can be used to extract multiple parameters from an rpact
  result object and support various output formats

### Improvements, issues, and changes

- Usage of pipe-operators improved
- Analysis progress messages are only displayed when R is used
  interactively
- Manual use of
  [`kable()`](https://docs.rpact.org/main/reference/kableParameterSet.md)
  for rpact result objects marked as deprecated, as the formatting and
  display will be handled automatically by rpact
- The order of all summary entries has been revised and optimized
- Minimum version of suggested package `ggplot2` changed from 2.2.0 to
  3.2.0
- Issues [\#41](https://github.com/rpact-com/rpact/issues/41),
  [\#44](https://github.com/rpact-com/rpact/issues/44),
  [\#46](https://github.com/rpact-com/rpact/issues/46), and
  [\#47](https://github.com/rpact-com/rpact/issues/47) fixed
- When analyzing with a two-sided test, an issue with the calculation of
  the conditional rejection probability was fixed
- Bug is fixed: `directionUpper = FALSE` has no influence in simulation
  for testing rates in one-sample situation

## rpact 4.0.0

CRAN release: 2024-05-31

### New features

- All reference classes in the package have been replaced by
  [R6](https://cran.r-project.org/package=R6) classes. This change
  brings significant advantages, including improved performance, more
  flexible and cleaner object-oriented programming, and enhanced
  encapsulation of methods and properties. The transition to R6 classes
  allows for more efficient memory management and faster execution,
  making the package more robust and scalable. Additionally, R6 classes
  provide a more intuitive and user-friendly interface for developers,
  facilitating the creation and maintenance of complex data structures
  and workflows
- Extension of the function
  [`getPerformanceScore()`](https://docs.rpact.org/main/reference/getPerformanceScore.md)
  for sample size recalculation rules to the setting of binary endpoints
  according to [Bokelmann et
  al. (2024)](https://doi.org/10.1186/s12874-024-02150-4)
- The
  [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md),
  [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md),
  and
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
  functions now support an enhanced `selectArmsFunction` argument.
  Previously, only `effectVector` and `stage` were allowed as arguments.
  Now, users can optionally utilize additional arguments for more
  powerful custom function implementations, including
  `conditionalPower`, `conditionalCriticalValue`,
  `plannedSubjects/plannedEvents`, `allocationRatioPlanned`,
  `selectedArms`, `thetaH1` (for means and survival), `stDevH1` (for
  means), `overallEffects`, and for rates additionally:
  `piTreatmentsH1`, `piControlH1`, `overallRates`, and
  `overallRatesControl`
- Same as above for
  [`getSimulationEnrichmentMeans()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentMeans.md),
  [`getSimulationEnrichmentRates()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentRates.md),
  and
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md).
  Specifically, support for population selection with
  `selectPopulationsFunction` argument based on predictive/posterior
  probabilities added (see
  [\#32](https://github.com/rpact-com/rpact/issues/32))
- The
  [`fetch()`](https://docs.rpact.org/main/reference/fetch.ParameterSet.md)
  and
  [`obtain()`](https://docs.rpact.org/main/reference/fetch.ParameterSet.md)
  functions can be used to extract a single parameter from an rpact
  result object, which is useful for writing pipe-operator linked
  commands

### Improvements, issues, and changes

- Issues [\#25](https://github.com/rpact-com/rpact/issues/25),
  [\#35](https://github.com/rpact-com/rpact/issues/35), and
  [\#36](https://github.com/rpact-com/rpact/issues/36) fixed
- Minor improvements

## rpact 3.5.1

CRAN release: 2024-02-27

- The internal fields `.parameterNames` and `.parameterFormatFunctions`
  were removed from all rpact result objects in favor of a more
  efficient solution
- Issues [\#15](https://github.com/rpact-com/rpact/issues/15),
  [\#16](https://github.com/rpact-com/rpact/issues/16),
  [\#17](https://github.com/rpact-com/rpact/issues/17),
  [\#19](https://github.com/rpact-com/rpact/issues/19), and
  [\#23](https://github.com/rpact-com/rpact/issues/23) fixed
- Fixed inconsistent naming of variables and class fields (issue
  [\#21](https://github.com/rpact-com/rpact/issues/21))
  - [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
    /
    [`getPowerSurvival()`](https://docs.rpact.org/main/reference/getPowerSurvival.md):
    - Field `eventsPerStage` replaced by `cumulativeEventsPerStage`
    - Field `singleEventsPerStage` added
  - [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
    - Field `eventsPerStage` replaced by `singleEventsPerStage`
    - Field `overallEventsPerStage` replaced by
      `cumulativeEventsPerStage`
  - [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md):
    - Field `eventsPerStage` replaced by `cumulativeEventsPerStage`
    - Field `singleNumberOfEventsPerStage` replaced by
      `singleEventsPerArmAndStage`
    - Field `singleEventsPerStage` added
  - [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md):
    - field `singleNumberOfEventsPerStage` replaced by
      `singleEventsPerSubsetAndStage`
- Test coverage CI/CD pipeline activated with the assistance of GitHub
  Actions, which runs `covr` and uploads the results to
  [codecov.io](https://app.codecov.io/gh/rpact-com)
- Minor improvements

## rpact 3.5.0

CRAN release: 2024-01-25

### New features

- The new functions
  [`getSampleSizeCounts()`](https://docs.rpact.org/main/reference/getSampleSizeCounts.md)
  and
  [`getPowerCounts()`](https://docs.rpact.org/main/reference/getPowerCounts.md)
  can be used to perform sample size calculations and the assessment of
  test characteristics for clinical trials with negative binomial
  distributed count data. This is possible for fixed sample size and
  group sequential designs. For the latter, the methodology described in
  Muetze et al. (2019) is implemented. These functions can also be used
  to perform blinded sample size reassessments according to Friede and
  Schmidli (2010).

### Improvements, issues, and changes

- Original Fortran 77 code of AS 251 included into the package, see
  functions `mvnprd`, `mvstud`, `as251Normal`, and `as251StudentT`
- R package `mnormt` dependency has been removed
- Argument `theta` can be used for plotting of sample size and power
  results
- Pipe operator usage improved
- Shiny app link changed to <https://demo.rpact.cloud>
- Several minor improvements

## rpact 3.4.0

CRAN release: 2023-07-03

### New features

- The new function
  [`getPerformanceScore()`](https://docs.rpact.org/main/reference/getPerformanceScore.md)
  calculates the conditional performance score, its sub-scores and
  components according to [Herrmann et
  al. (2020)](https://doi.org/10.1002/sim.8534) for a given simulation
  result from a two-stage design
- `allocationRatioPlanned` for simulating multi-arm and enrichment
  designs can be a vector of length kMax, the number of stages
- [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md)
  (short:
  [`rcmd()`](https://docs.rpact.org/main/reference/getObjectRCode.md)):
  with the new arguments `pipeOperator` and `output` many new output
  variants can be specified, e.g., the native R pipe operator or the
  magrittr pipe operator can be used
- Generic function
  [`knitr::knit_print`](https://rdrr.io/pkg/knitr/man/knit_print.html)
  for all result objects implemented and automatic code chunk option
  `results = 'asis'` activated

### Improvements, issues, and changes

- Improved speed of numerical computation of group sequential designs
  and test characteristics
- Multivariate t distribution restricted to `df <= 500` because of
  erroneous results in `mnormt` package otherwise. For `df > 500`,
  multivariate normal distribution is used
- Performance of cumulative distribution function and survival function
  plot improved
- Test coverage extended and improved
- Descriptions for all class fields added
- Renamed field `omega` to `chi` in class `TrialDesignPlanSurvival`
- Several minor improvements

## rpact 3.3.4

CRAN release: 2023-02-14

- Rcpp sugar function `sapply` removed from C++ code to stop deprecated
  warnings on r-devel-linux-x86_64-fedora-clang
- Minor improvements

## rpact 3.3.3

CRAN release: 2023-02-13

- `allocationRatioPlanned` for simulating means and rates for a two
  treatment groups design can be a vector of length kMax, the number of
  stages
- `calcSubjectsFunction` can be used in C++ version for simulating means
  and rates
- `calcEventsFunction` added in getSimulationSurvival()
- [`getPerformanceScore()`](https://docs.rpact.org/main/reference/getPerformanceScore.md)
  added: calculates the performance score for simulation means results
  (1 and 2 groups; 2 stages)
- Performance of simulation rates improved for 1 and 2 groups (by
  translating from R to C++)
- Performance of simulation means improved for 1 and 2 groups
- Two-sided O’Brien and Fleming beta-spending function corrected
- Issue in plot type 5 for sample size means and rates fixed
- Added dependency on R \>= 3.6.0
- Minor improvements

## rpact 3.3.2

CRAN release: 2022-11-04

- Design objects can be piped into
  [`getDataset()`](https://docs.rpact.org/main/reference/getDataset.md)
  to enable pipe syntax for analysis, e.g.,
  `getDesignGroupSequential() |> getDataset(dataMeans) |> getAnalysisResults()`
- Performance of simulation means improved for 1 and 2 groups (by
  translating from R to C++)
- Total test time was cut in half by improving simulation performance
  and enabling parallel testing
- `SystemRequirements: C++11` added to DESCRIPTION to enable C++ 11
  compilation on R 3.x
- Minor improvements

## rpact 3.3.1

CRAN release: 2022-08-24

- Help pages improved
- Parameter `betaAdjustment` can also be used in
  [`getDesignInverseNormal()`](https://docs.rpact.org/main/reference/getDesignInverseNormal.md)
- `subsets` removed from result of
  [`getWideFormat()`](https://docs.rpact.org/main/reference/getWideFormat.md)
  for non-enrichment datasets
- Summary of enrichment survival simulation results improved
- Parameter `populations` in
  [`getSimulationEnrichmentMeans()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentMeans.md),
  [`getSimulationEnrichmentRates()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentRates.md),
  and
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
  has been removed since it is always derived from `effectList`
- Bug fixed in
  [`getSimulationEnrichmentRates()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentRates.md)
  for calculated non-integer number of subjects
- Futility probabilities and futility bounds corrected for two-sided
  beta-spending function approach
- [`getRawData()`](https://docs.rpact.org/main/reference/getRawData.md):
  the resulting `data.frame` now contains the correct `stopStage` and
  `lastObservationTime` (formerly `observationTime`)
- `deltaWT` is provided with three decimal points for typeOfDesign =
  “WToptimum”
- Generic `as.data.frame` functions improved
- testthat version changed to edition 3
- The rpact source code has been published on GitHub and the bug report
  link has been changed to <https://github.com/rpact-com/rpact/issues>
- Minor improvements

## rpact 3.3.0

CRAN release: 2022-06-15

### New features

- Two-sided beta-spending approach with binding and non-binding futility
  bounds
- Delayed response utility added in design specification

### Improvements, issues, and changes

- [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md):
  single stage treatment arm specific event numbers account for
  selection procedure
- User defined selection function can be used in
  [`getSimulationEnrichmentRates()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentRates.md)
  and
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
- Design summary extended by information of
  [`getDesignCharacteristics()`](https://docs.rpact.org/main/reference/getDesignCharacteristics.md)
- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  the result object now contains the new parameter
  `overallEventsPerStage`, which contains the values previously given in
  `eventsPerStage` (it was “cumulative” by mistake); `eventsPerStage`
  contains now the non-cumulative values as expected
- Minor improvements

## rpact 3.2.3

CRAN release: 2022-03-02

- Performance of group sequential and Fisher’s combination test designs
  improved
- ‘register’ storage class specifier removed from C++ sources
- Minor improvements

## rpact 3.2.2

CRAN release: 2022-02-28

- Performance of group sequential and Fisher’s combination test designs
  improved (by translating from R to C++)
- Numerical issue in analysis time calculation for survival design in
  specific cases resolved
- The internally used minimum quantile function value was changed from
  `stats::qnorm(1e-323)` to `stats::qnorm(1e-100)`
- Unit tests extended
- Minor improvements

## rpact 3.2.1

CRAN release: 2022-01-06

- C++ warning “using integer absolute value function ‘abs’ when argument
  is of floating point type” under r-devel-linux-x86_64-debian-clang
  removed
- getDataset: support of emmeans result objects as input improved
- [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md):
  issue with zero values in the argument ‘userAlphaSpending’ fixed
- Minor improvements

## rpact 3.2.0

CRAN release: 2021-12-16

### New features

- Simulation tools for enrichment design testing means, rates, and
  hazard ratios: function
  [`getSimulationEnrichmentMeans()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentMeans.md),
  [`getSimulationEnrichmentRates()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentRates.md),
  [`getSimulationEnrichmentSurvival()`](https://docs.rpact.org/main/reference/getSimulationEnrichmentSurvival.md)
  available for simulation of enrichment designs; note that this is a
  novel implementation, hence experimental
- [`getDesignGroupSequential()`](https://docs.rpact.org/main/reference/getDesignGroupSequential.md)
  /
  [`getDesignInverseNormal()`](https://docs.rpact.org/main/reference/getDesignInverseNormal.md):
  new typeOfDesign = “noEarlyEfficacy” added

### Improvements, issues, and changes

- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  bug fixed for accruallIntensity = 0 at some accrual intervals
- For observed conditional power, standardized theta not truncated to 0
  any more in
  [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md),
  [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md),
  and
  [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md)
- Conditional power calculation for analysis rates takes into account
  differently the null value of condErrorRate
- Function
  [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md):
  a problem with downloading full set of unit tests under Debian/Linux
  has been fixed
- Generic function
  [`kable()`](https://docs.rpact.org/main/reference/kableParameterSet.md)
  improved: optional knitr::kable arguments enabled, e.g., format
- In print and summary output, “overall” renamed to “cumulative” if
  means, stDevs, or rate are calculated over stages rather than
  stage-wise
- getDataset: support of emmeans result objects as input improved
- Numerical accuracy of [`qnorm()`](https://rdrr.io/r/stats/Normal.html)
  calculations improved
- Analysis enrichment results now support the generic function
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
- Naming of the stage results parameters in the print output improved
- New example data added: “rawDataTwoArmNormal”
- Issue in summary fixed: earlyStop and rejectPerStage were no longer
  displayed
- Minor improvements

## rpact 3.1.1

CRAN release: 2021-08-27

- Performance of two-sided Pampallona & Tsiatis design improved
- 12 example datasets added
- Sample sizes in plots now have the same format as in print output;
  format can be changed using setOutputFormat()
- getDataset supports emmeans result objects as input
- Print output of simulation results improved
- Added dependency on R \>= 3.5.0 because serialized objects in
  serialize/load version 3 cannot be read in older versions of R
- Plot label interface for configuration via the rpact Shiny app
  implemented
- Minor improvements

## rpact 3.1.0

CRAN release: 2021-06-10

### New features

- Analysis tools for enrichment design testing means, rates, and hazard
  ratios: function
  [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
  generalized for enrichment designs; function
  [`getDataset()`](https://docs.rpact.org/main/reference/getDataset.md)
  generalized for entering stratified data; manual extended for
  enrichment designs
- Automatic boundary recalculations during the trial for analysis with
  alpha spending approach, including under- and over-running: setup via
  the optional parameters ‘maxInformation’ and ‘informationEpsilon’ in
  function
  [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md)
- The new function
  [`getObjectRCode()`](https://docs.rpact.org/main/reference/getObjectRCode.md)
  (short:
  [`rcmd()`](https://docs.rpact.org/main/reference/getObjectRCode.md))
  returns the original R command which produced any rpact result object,
  including all dependencies
- [`getWideFormat()`](https://docs.rpact.org/main/reference/getWideFormat.md)
  and
  [`getLongFormat()`](https://docs.rpact.org/main/reference/getLongFormat.md)
  return a dataset object in wide format (unstacked) or long format
  (narrow, stacked)
- Generic function
  [`kable()`](https://docs.rpact.org/main/reference/kableParameterSet.md)
  returns the output of an rpact result object formatted in Markdown.
- Generic function [`t()`](https://rdrr.io/r/base/t.html) returns the
  transpose of an rpact result object

### Improvements, issues, and changes

- New argument ‘plotSettings’ added to all plot functions
- Summary for design, simulation, and analysis unified and extended
- Issue in
  [`getDesignFisher()`](https://docs.rpact.org/main/reference/getDesignFisher.md)
  fixed: `getDesignFisher(method = "noInteraction", kMax = 3)` and
  `getDesignFisher(method = "noInteraction")` produced different results
- ‘normalApproximation’ default value changed to TRUE for multi-arm
  analysis of rates
- Repeated p-values: in search algorithm, upper bound of significance
  level corrected when considering binding futility bounds
- [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md):
  the default call is now running only a small subset of all available
  unit tests; with the new argument ‘connection’ the owners of the rpact
  validation documentation can enter a ‘token’ and a ‘secret’ to get
  full access to all unit tests
- Scaling of grid plots improved
- Minor improvements

## rpact 3.0.4

CRAN release: 2021-03-02

- Beta-spending function approach with binding futility bounds
- Pampallona & Tsiatis design with binding and non-binding futility
  bounds
- Argument ‘accrualIntensityType’ added to
  [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md),
  [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md),
  [`getNumberOfSubjects()`](https://docs.rpact.org/main/reference/getNumberOfSubjects.md),
  and
  [`getEventProbabilities()`](https://docs.rpact.org/main/reference/getEventProbabilities.md)
- Specification of Weibull survival times possible through definition of
  hazard rates or medians in simulation tool
- Minor improvements

## rpact 3.0.3

CRAN release: 2020-12-01

- New utility functions
  [`getParameterCaption()`](https://docs.rpact.org/main/reference/getParameterCaption.md)
  and
  [`getParameterName()`](https://docs.rpact.org/main/reference/getParameterName.md)
  implemented
- Design parameters added to simulation print output
- Generic function [`as.matrix()`](https://rdrr.io/r/base/matrix.html)
  improved for several result objects
- Issue in
  [`getAvailablePlotTypes()`](https://docs.rpact.org/main/reference/getAvailablePlotTypes.md)
  for sample size and power results fixed
- Issue for `getDesignFisher(kMax = 1)` in `getSimulationMultiArm...()`
  fixed
- [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md):
  correlation of log-rank statistics revised and improved
- [`getSimulationMultiArmMeans()`](https://docs.rpact.org/main/reference/getSimulationMultiArmMeans.md):
  name of the first effectMeasure option “effectDifference” changed to
  “effectEstimate”
- `getSimulation[MultiArm][Means/Rates/Survival]()`: argument
  ‘showStatistics’ now works correctly and is consistently FALSE by
  default for multi-arm and non-multi-arm
- `getSimulation[MultiArm]Survival()`: generic function
  [`summary()`](https://rdrr.io/r/base/summary.html) improved
- [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md):
  generic function [`summary()`](https://rdrr.io/r/base/summary.html)
  improved
- [`getAccrualTime()`](https://docs.rpact.org/main/reference/getAccrualTime.md):
  improved and new argument ‘accrualIntensityType’ added
- Header text added to design summaries
- [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md):
  field ‘studyDurationH1’ in result object was replaced by
  ‘studyDuration’, i.e., ‘studyDurationH1’ is deprecated and will be
  removed in future versions
- Minor changes in the inline help and manual
- Minor improvements

## rpact 3.0.2

CRAN release: 2020-11-09

- [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md):
  plannedEvents redefined as overall events over treatment arms
- [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md):
  element overallPooledStDevs added; print output improved
- Unit tests improved: test coverage and references to the functional
  specification optimized
- plot type 13 of
  [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
  with user defined lambdas with different lengths: issue fixed
- Minor improvements

## rpact 3.0.1

CRAN release: 2020-09-25

- Vignette “rpact: Getting Started” included into the package
- New summary output option “rpact.summary.width” added
- Generic function [`summary()`](https://rdrr.io/r/base/summary.html)
  improved for several result objects
- Result output of function
  [`testPackage()`](https://docs.rpact.org/main/reference/testPackage.md)
  improved
- `getSimulationMultiArm[Means/Rates/Survival]()`: stage index corrected
  for user defined calcSubjectsFunction or calcEventsFunction
- [`getSimulationMultiArmRates()`](https://docs.rpact.org/main/reference/getSimulationMultiArmRates.md):
  adjustment for identical simulated rates to account for ties
- [`getSimulationMultiArmSurvival()`](https://docs.rpact.org/main/reference/getSimulationMultiArmSurvival.md):
  corrected correlation of test statistics
- Output formatting improved
- Minor improvements

## rpact 3.0.0

CRAN release: 2020-09-07

### New features

- Simulation tools for multi-arm design testing means, rates, and hazard
  ratios
- Analysis tools for multi-arm design testing means, rates, and hazard
  ratios
- [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md):
  exact versions for testing a rate (one-sample case) and equality of
  rates (two-sample case)
- getDataset: multi-arm datasets for means, rates, and survival data
- Analysis of fixed designs
- Summary for analysis and simulation result objects newly implemented
- Summary for most rpact result objects substantially improved and
  enhanced
- [`getEventProbabilities()`](https://docs.rpact.org/main/reference/getEventProbabilities.md):
  plot of result object
- [`getNumberOfSubjects()`](https://docs.rpact.org/main/reference/getNumberOfSubjects.md):
  plot of result object
- Visual comparison of two designs: `plot(design1, design2)`
- Functions setOutputFormat and getOutputFormat implemented: definition
  of user defined output formats
- [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md):
  thetaH1 and stDevH1 can be specified for assessment of sample size
  recalculation (replaces thetaStandardized)
- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  separate p-values added to the aggregated simulation data for Fisher
  designs
- [`getSimulationMeans()`](https://docs.rpact.org/main/reference/getSimulationMeans.md),
  [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md):
  Cumulated number of subjects integrated in getData object
- `getSimulation[MultiArm][Means/Rates/Survival]()`: new logical
  argument ‘showStatistics’ added
- Example datasets (csv files) added to the package
- plot type “all”: plot all available plots of an object in one step
  using `plot(x, type = "all")`
- plot type improved: ‘type’ now can be a vector, e.g.,
  `plot(x, type = c(1, 3))`
- `plot(x, grid = 1)`: new plot argument ‘grid’ enables the plotting of
  2 or more plots in one graphic

### Improvements, issues, and changes

- [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md):
  list output implemented analogous to the output of all other rpact
  objects
- [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md):
  the following stage result arguments were removed from result object
  because they were redundant: effectSizes, testStatistics, and pValues.
  Please use the ‘.stageResults’ object to access them, e.g.,
  results\$.stageResults\$effectSizes
- [`getAnalysisResults()`](https://docs.rpact.org/main/reference/getAnalysisResults.md):
  the following design arguments were removed from result object because
  they were redundant: stages, informationRates, criticalValues,
  futilityBounds, alphaSpent, and stageLevels. Please use the ‘.design’
  object to access them, e.g., results\$.design\$informationRates
- Optional argument ‘stage’ removed from functions getConditionalPower,
  getConditionalRejectionProbabilities, getFinalPValue,
  getRepeatedPValues, and getTestActions
- Function testPackage improved, e.g., results will be displayed now on
  screen
- Help system renewed and approved, e.g., help for corresponding generic
  functions (e.g., plot) linked where applicable
- Function getPiecewiseSurvivalTime improved: pi1 and pi2 will not be
  calculated any longer for lambda- or median-based definitions;
  eventTime only required for pi-based definitions
- `plot(x, showSource = TRUE)` improved for all rpact result objects x
- Performance of plotting analysis results of Fisher designs improved
- [`getSimulationRates()`](https://docs.rpact.org/main/reference/getSimulationRates.md):
  issue for futility stopping for Fisher’s combination test fixed
- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  issue for expected number of events fixed
- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  if eventsNotAchieved \> 0, rejection/futility rate and analysis time
  is estimated for valid simulation runs
- [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  output improved for lambda1/median1/hazardRatio with length \> 1
- [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md):
  calculation of the maximum number of subjects given the provided
  argument ‘followUpTime’ improved
- [`getPiecewiseSurvivalTime()`](https://docs.rpact.org/main/reference/getPiecewiseSurvivalTime.md):
  delayed response via list-based piecewiseSurvivalTime definition
  enabled
- [`getAccrualTime()`](https://docs.rpact.org/main/reference/getAccrualTime.md)
  /
  [`getSimulationSurvival()`](https://docs.rpact.org/main/reference/getSimulationSurvival.md):
  issue with the calculation of absolute accrual intensity by given
  relative accrual intensity fixed
- [`getRawData()`](https://docs.rpact.org/main/reference/getRawData.md):
  issue for multiple pi1 solved
- Implementation of the generic function ‘names’ improved
- Test coverage improved: lots of new unit tests added
- License information in the DESCRIPTION file corrected: changed from
  GPL-3 to LGPL-3
- Minor improvements

## rpact 2.0.6

CRAN release: 2019-12-12

- Boundaries on effect scale for testing means now accounts for the
  unknown variance case
- `getAnalysisSurvival()`: calculation of stage wise results not more in
  getStageResults
- [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md):
  the calculation of ‘effectSizes’ for survival data and thetaH0 != 1
  was corrected
- [`getDataset()`](https://docs.rpact.org/main/reference/getDataset.md)
  of survival data: issue with the internal storage of log ranks fixed
- Sample size plot: issue for kMax = 1 fixed
- [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
  with piecewise survival time: issue with calculation of
  ‘maxNumberOfSubjects’ for given ‘followUpTime’ fixed
- Internal Shiny app interface improved
- Minor improvements

## rpact 2.0.5

CRAN release: 2019-11-08

- Assumed median survival time:
  get\[SampleSize/Power/Simulation\]Survival now support direct input of
  arguments ‘median1’ and ‘median2’
- Output of generic function
  [`summary()`](https://rdrr.io/r/base/summary.html) improved
- Plot type 5 of getPower\[…\] and getSimulation\[…\] objects improved
- Output of
  [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
  with given maxNumberOfSubjects improved
- Output of `get[SampleSize/Power]Survival()` for Kappa != 1 improved
- Assert function for minNumberOfSubjectsPerStage corrected for
  undefined conditionalPower
- Two-sided boundaries on effect scale in survival design improved
- Error in [`summary()`](https://rdrr.io/r/base/summary.html) for
  `getDesign[...]()` fixed
- Other minor improvements

## rpact 2.0.4

CRAN release: 2019-10-02

- Incorrect output of function
  [`summary()`](https://rdrr.io/r/base/summary.html) fixed for
  `getSampleSize[...]()` and `getPower[...]()`
- as.data.frame: default value of argument ‘niceColumnNamesEnabled’
  changed from TRUE to FALSE

## rpact 2.0.3

CRAN release: 2019-09-20

### New features

- Plot function for Fisher design implemented
- Generic function [`summary()`](https://rdrr.io/r/base/summary.html)
  implemented for `getDesign[...]()`, `getSampleSize[...]()`,
  `getPower[...]()`, and `getSimulation[...]()` results: a simple
  boundary summary will be displayed

### Improvements, issues, and changes

- Generic function as.data.frame improved for `getDesign[...]()`,
  `getSampleSize[...]()`, `getPower[...]()`, and `getSimulation[...]()`
  results
- Output of
  [`getStageResults()`](https://docs.rpact.org/main/reference/getStageResults.md)
  improved
- Improvements for Shiny app compatibility and better Shiny app
  performance
- Repeated p-values are no longer calculated for typeOfDesign =
  “WToptimum”
- Piecewise survival time improved for numeric definition: median and pi
  will not be calculated and displayed any longer
- Plot: legend title and tick mark positioning improved; optional
  arguments xlim and ylim implemented
- Sample size/power: usage of argument ‘twoSidedPower’ optimized
- Performance of function rpwexp/getPiecewiseExponentialRandomNumbers
  improved (special thanks to Marcel Wolbers for his example code)
- For group sequential designs a warning will be displayed if
  information rates from design not according to data information
- Format for output of standard deviation optimized

## rpact 2.0.2

CRAN release: 2019-07-24

- Minor corrections in the inline help
- Labeling of lower and upper critical values (effect scale) reverted
- Simulation for Fisher’s combination test corrected
- Parameter minNumberOfAdditionalEventsPerStage renamed to
  minNumberOfEventsPerStage
- Parameter maxNumberOfAdditionalEventsPerStage renamed to
  maxNumberOfEventsPerStage
- Parameter minNumberOfAdditionalSubjectsPerStage renamed to
  minNumberOfSubjectsPerStage
- Parameter maxNumberOfAdditionalSubjectsPerStage renamed to
  maxNumberOfSubjectsPerStage
- Output of function
  [`getAccrualTime()`](https://docs.rpact.org/main/reference/getAccrualTime.md)
  improved
- Validation of arguments maxNumberOfIterations, allocation1, and
  allocation2 added: check for positive integer
- Function
  [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md)
  improved: numeric search for accrualTime if followUpTime is given
- Default value improved for analysis tools: if no effect was specified
  for conditional power calculation, the observed effect is selected
- Fixed: function getDataset produced an error if only one log-rank
  value and one event was defined
- Number of subjects per treatment arm are provided in output of
  simulation survival if allocation ratio != 1
- Function getSimulationSurvival improved: first value of
  minNumberOfEventsPerStage and maxNumberOfEventsPerStage must be NA or
  equal to first value of plannedSubjects

## rpact 2.0.1

CRAN release: 2019-05-29

- Function base::isFALSE replaced to guarantee R 3.4.x compatibility
- C++ compiler warning on r-devel-linux-x86_64-debian-clang system
  removed
- C++ compiler error on r-patched-solaris-x86 system fixed

## rpact 2.0.0

CRAN release: 2019-05-28

### New features

- Power calculation at given or adapted sample size for means, rates and
  survival data
- Sample size and power calculation for survival trials with piecewise
  accrual time and intensity
- Sample size and power calculation for survival trials with exponential
  survival time, piecewise exponential survival time and survival times
  that follow a Weibull distribution
- Simulation tool for survival trials; our simulator is very fast
  because it was implemented with C++. Adaptive event number
  recalculations based on conditional power can be assessed
- Simulation tool for designs with continuous and binary endpoints.
  Adaptive sample size recalculations based on conditional power can be
  assessed
- Comprehensive and unified tool for performing sample size calculation
  for fixed sample size design
- Enhanced plot functionalities

### Improvements, issues, and changes

- Fisher design, analysis of means or rates, conditional rejection
  probabilities (CRP): calculation issue fixed for stage \> 2
- Call of getSampleSize\[Means/Rates/Survival\] without design argument
  implemented
- For all [`set.seed()`](https://rdrr.io/r/base/Random.html) calls
  ‘kind’ and ‘normal.kind’ were specified as follows: kind =
  “Mersenne-Twister”, normal.kind = “Inversion”
- Minor code optimizations, e.g. ‘return()’ replaced by
  ‘return(invisible())’ if reasonable
- Bug in
  [`readDatasets()`](https://docs.rpact.org/main/reference/readDatasets.md)
  fixed: variable names ‘group’ and ‘groups’ are now accepted
- “Overall reject per stage” and “Overall futility per stage” renamed to
  “Overall reject” and “Overall futility”, respectively (also variable
  names)
- Labels “events..” and “..patients..” consistently changed to “#
  events..” and “# patients…”, respectively
- Output format for ‘allocationRatioPlanned’ specified
- Method ‘show’ of class ‘ParameterSet’ expanded: R Markdown output
  features implemented
- [`getSampleSizeSurvival()`](https://docs.rpact.org/main/reference/getSampleSizeSurvival.md):
  argument ‘maxNumberOfPatients’ was renamed in ‘maxNumberOfSubjects’
- Result output, inline help and documentation: the word ‘patient’ was
  replaced by ‘subject’
- Variables ‘numberOfSubjectsGroup1’ and ‘numberOfSubjectsGroup2’ were
  renamed to ‘numberOfSubjects1’ and ‘numberOfSubjects1’
- Final p-values for two-sided test (group sequential, inverse normal,
  and Fisher combination test) available
- Upper and lower boundaries on effect scale for testing rates in two
  samples

## rpact 1.0.0

CRAN release: 2018-10-30

- First release of rpact

### Optimal conditional error updates

- Applied the constraint-related fixes from optconerrf 1.0.3: bounds now
  enter the selection between competing conditional error solutions at
  high conditional power, and infeasible integrated bounds are detected
  before calibration.
- Clarified that conditional power functions do not guarantee optimality
  and that conditional power also limits the conditional error in the
  continuation region.
