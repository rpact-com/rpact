#' Field description: variance method
#' @field varianceMethod Requested variance method for two-sample t plans. The default \code{"auto"} retains the design-specific choice. Explicit \code{"welch"} uses separate group variances even with equal planned standard deviations. Explicit \code{"pooled"} also supports unequal planned standard deviations in inverse normal simulations with fixed or adaptive cohorts and in fixed or group sequential simulations with fixed cohorts. Is a single character value.
#' @keywords internal
