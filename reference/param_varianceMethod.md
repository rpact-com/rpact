# Variance Method for Two-Sample Means

Variance Method for Two-Sample Means

## Arguments

- varianceMethod:

  Variance method for two-sample t plans. The default `"auto"` preserves
  the existing design-specific choice. Use `"welch"` for separate group
  variance estimates, including when planned standard deviations are
  equal, or `"pooled"` to pool the observed variances. Unequal planned
  standard deviations are supported in one-sided power calculations for
  fixed and two- to ten-stage inverse normal designs, in inverse normal
  simulations with fixed or adaptive cohorts, and in fixed or group
  sequential simulations with fixed cohorts.
