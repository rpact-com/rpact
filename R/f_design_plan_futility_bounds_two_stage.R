## |
## |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
## |  This file is part of the rpact R package.
## |
## |  RPACT - Statistical Tools for Drug Development
## |
## |  Authors: Gernot Wassmer, PhD, and Friedrich Pahlke, PhD
## |  SPDX-FileCopyrightText: RPACT GmbH, Germany <info@rpact.com>
## |  SPDX-License-Identifier: LGPL-3.0-only
## |
## |  Licensed under the GNU Lesser General Public License, version 3.
## |  License text: https://www.gnu.org/licenses/lgpl-3.0.html
## |
## |  Package documentation: https://www.rpact.org
## |  Resources and customer portal: https://connect.rpact.app
## |  Consulting and services: https://www.rpact.com
## |  Contact: info@rpact.com
## |

#' @include f_design_plan_sample_size_futility.R
NULL

#'
#' @title
#' Bound the Standard Normal Density
#'
#' @description
#' Returns the minimum and maximum standard normal density over the range of
#' the supplied Z values.
#'
#' @noRd
#'
.normalDensityRange <- function(zValues) {
    closestToZero <- max(min(zValues), -max(zValues), 0)
    return(stats::dnorm(c(max(abs(zValues)), closestToZero)))
}

#'
#' @title
#' Bound the Two-Stage Power Derivative
#'
#' @description
#' In centered bivariate normal coordinates, let `L` and `U` delimit interim
#' continuation and `V` denote final efficacy. Power is `P(L < X < U, Y >=
#' V)` plus `P(X >= U)` when early efficacy is enabled. Bounds on densities
#' and conditional probabilities at these three moving edges enclose the
#' derivative over the interval.
#'
#' @param interimFutilityZ The interval endpoints on the directed interim
#'   futility Z scale, or a single Z value.
#'
#' @noRd
#'
.twoStagePowerDerivativeRange <- function(interimFutilityZ, curve) {
    correlation <- curve$rho
    conditionalSD <- curve$conditionalSD
    interimFutilityBound <- pmin(C_UPPER_BOUNDS_DEFAULT,
        (1 - curve$interimDrift) * interimFutilityZ - curve$interimOffset)
    interimEfficacyBound <- pmin(C_UPPER_BOUNDS_DEFAULT,
        curve$critical[1L] - curve$interimDrift * interimFutilityZ - curve$interimOffset)
    finalEfficacyBound <- pmin(C_UPPER_BOUNDS_DEFAULT, pmax(C_FUTILITY_BOUNDS_DEFAULT,
        curve$critical[2L] - curve$finalDrift * interimFutilityZ - curve$finalOffset))

    # First-look probabilities cap the upper tail. The second-look integration
    # additionally clips both ends of the continuation region from below.
    gridLower <- pmax(C_FUTILITY_BOUNDS_DEFAULT, interimFutilityBound)
    gridUpper <- pmax(C_FUTILITY_BOUNDS_DEFAULT, interimEfficacyBound)
    interimDrift <- curve$interimDrift * (mean(interimEfficacyBound) < C_UPPER_BOUNDS_DEFAULT)
    finalDrift <- curve$finalDrift * (mean(finalEfficacyBound) > C_FUTILITY_BOUNDS_DEFAULT &&
        mean(finalEfficacyBound) < C_UPPER_BOUNDS_DEFAULT)
    interimEfficacyContribution <- interimDrift * .normalDensityRange(interimEfficacyBound)
    if (mean(interimEfficacyBound) <= C_FUTILITY_BOUNDS_DEFAULT) {
        interimEfficacyContribution <- (as.integer(curve$earlyEfficacy) - 1) * rev(interimEfficacyContribution)
    } else if (curve$earlyEfficacy) {
        interimEfficacyContribution <- interimEfficacyContribution * stats::pnorm(range((finalEfficacyBound -
            correlation * interimEfficacyBound) / conditionalSD))
    } else {
        interimEfficacyContribution <- -rev(interimEfficacyContribution * stats::pnorm(range((correlation *
            interimEfficacyBound - finalEfficacyBound) / conditionalSD)))
    }
    interimFutilityContribution <- (1 - curve$interimDrift) * .normalDensityRange(interimFutilityBound) *
        (mean(interimFutilityBound) < C_UPPER_BOUNDS_DEFAULT)
    if (mean(interimFutilityBound) > C_FUTILITY_BOUNDS_DEFAULT) {
        interimFutilityContribution <- interimFutilityContribution * stats::pnorm(range((correlation *
            interimFutilityBound - finalEfficacyBound) / conditionalSD))
    }
    upperConditionalCDF <- stats::pnorm(range((gridUpper - correlation * finalEfficacyBound) / conditionalSD))
    lowerConditionalCDF <- stats::pnorm(range((gridLower - correlation * finalEfficacyBound) / conditionalSD))
    finalEfficacyContribution <- finalDrift * .normalDensityRange(finalEfficacyBound) * pmax(0,
        upperConditionalCDF - rev(lowerConditionalCDF))
    return(interimEfficacyContribution - rev(interimFutilityContribution) + finalEfficacyContribution)
}

#'
#' @title
#' Report a Two-Stage Resolution Failure
#'
#' @description
#' Reports that the search could not resolve all target-power intervals for
#' the alternative.
#'
#' @noRd
#'
.stopTwoStagePowerResolution <- function(curve) {
    stopRuntimeIssue(
        "Could not resolve all target-power intervals for alternative ", curve$alternative, ".",
        functionName = curve$functionName, parameter = curve$parameter,
        value = curve$alternative,
        constraint = "all target-power intervals numerically resolved",
        context = list(targetPower = curve$target),
        diagnosticId = "futility.sample_size_interval_resolution")
}

#'
#' @title
#' Partition the Two-Stage Power Curve
#'
#' @description
#' Identifies monotone pieces and small neighborhoods of stationary points.
#' On an unresolved piece the interval width times the largest absolute
#' derivative bounds power uncertainty.
#'
#' @noRd
#'
.partitionTwoStagePower <- function(left, right, curve, depth = 0L) {
    derivative <- .twoStagePowerDerivativeRange(c(left, right), curve)
    direction <- if (derivative[1L] > 0) {
        1L
    } else if (derivative[2L] < 0) {
        -1L
    } else {
        0L
    }
    uncertainty <- (right - left) * max(abs(derivative))
    if (direction != 0L || uncertainty <= 1e-13) {
        return(data.frame(left = left, right = right, direction = direction, uncertainty = uncertainty))
    }
    midpoint <- (left + right) / 2
    if (depth >= 60L || midpoint <= left || midpoint >= right) {
        .stopTwoStagePowerResolution(curve)
    }
    return(rbind(.partitionTwoStagePower(left, midpoint, curve, depth + 1L),
        .partitionTwoStagePower(midpoint, right, curve, depth + 1L)))
}

#'
#' @title
#' Evaluate the Two-Stage Power Derivative
#'
#' @description
#' Returns the lower derivative bound at a single directed interim futility Z
#' value.
#'
#' @noRd
#'
.getTwoStagePowerDerivative <- function(interimFutilityZ, curve) {
    return(.twoStagePowerDerivativeRange(interimFutilityZ, curve)[1L])
}

#'
#' @title
#' Find Two-Stage Power Search Knots
#'
#' @description
#' Finds clipping breakpoints and stationary points on the directed interim
#' futility Z scale, which is proportional to the square root of the sample
#' size.
#'
#' @noRd
#'
.getTwoStagePowerKnots <- function(left, right, curve) {
    clippingBounds <- c(C_FUTILITY_BOUNDS_DEFAULT, C_UPPER_BOUNDS_DEFAULT)
    breaks <- c((curve$interimOffset + clippingBounds) / (1 - curve$interimDrift),
        (curve$critical[1L] - curve$interimOffset - clippingBounds) / curve$interimDrift,
        (curve$critical[2L] - curve$finalOffset - clippingBounds) / curve$finalDrift)
    knots <- sort(unique(c(left, breaks[breaks > left & breaks < right], right)))
    extrema <- numeric()
    for (knotIndex in seq_len(length(knots) - 1L)) {
        pieces <- .partitionTwoStagePower(knots[knotIndex], knots[knotIndex + 1L], curve)
        runs <- rle(pieces$direction)
        ends <- cumsum(runs$lengths)
        for (runIndex in which(runs$values == 0L)) {
            rows <- seq.int(ends[runIndex] - runs$lengths[runIndex] + 1L, ends[runIndex])
            if (sum(pieces$uncertainty[rows]) > 1e-11) {
                .stopTwoStagePowerResolution(curve)
            }
            lowerBracket <- pieces$left[rows[1L]]
            upperBracket <- pieces$right[ends[runIndex]]
            stationaryPoint <- (lowerBracket + upperBracket) / 2
            if (.getTwoStagePowerDerivative(lowerBracket,
                curve) * .getTwoStagePowerDerivative(upperBracket, curve) < 0) {
                stationaryPoint <- .getOneDimensionalRoot(.getTwoStagePowerDerivative, curve = curve,
                    lower = lowerBracket, upper = upperBracket, tolerance = 1e-14,
                        callingFunctionInformation = curve$functionName)
                if (!is.finite(stationaryPoint)) {
                    .stopTwoStagePowerResolution(curve)
                }
            }
            extrema <- c(extrema, stationaryPoint)
        }
        # A stationary point can coincide exactly with a subdivision boundary.
        boundaryExtrema <- which(utils::head(pieces$direction, -1L) * utils::tail(pieces$direction, -1L) < 0)
        extrema <- c(extrema, pieces$right[boundaryExtrema])
    }
    return(sort(unique(c(knots, extrema))))
}

#'
#' @title
#' Evaluate the Two-Stage Power Residual
#'
#' @description
#' Converts the directed interim futility Z value to a sample size and
#' evaluates power minus target power.
#'
#' @noRd
#'
.getTwoStagePowerResidual <- function(interimFutilityZ, curve, designPlan, scenario) {
    sampleSize <- max(1, (interimFutilityZ / curve$unitBound)^2)
    return(.getSampleSizePowerResidual(log(sampleSize), designPlan, scenario, curve$target))
}

#'
#' @title
#' Find Two-Stage Target Power Intervals
#'
#' @description
#' Finds the sample size intervals attaining target power, including isolated
#' contacts at extrema and endpoints at the design limit.
#'
#' @noRd
#'
.getTwoStageTargetIntervals <- function(designPlan, scenario, unitBound, limit, target) {
    correlation <- sqrt(designPlan$.design$informationRates[1L])
    drift <- scenario$slope / unitBound
    curve <- list(unitBound = unitBound, target = target, alternative = scenario$alternative,
        rho = correlation, conditionalSD = sqrt(1 - designPlan$.design$informationRates[1L]),
        critical = .getCriticalValues(designPlan$.design),
        interimDrift = correlation * drift, finalDrift = drift,
        interimOffset = correlation * scenario$correction, finalOffset = scenario$correction,
        functionName = scenario$functionName, parameter = scenario$parameter,
        earlyEfficacy = .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, c(1, 1))[1L] == 1)
    if (!is.finite(limit$maximum) || !is.finite(curve$finalDrift)) {
        .stopTwoStagePowerResolution(curve)
    }
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    maximumInterimFutilityZ <- max(unitBound, sqrt(limit$maximum) * unitBound * (1 - 16 * .Machine$double.eps))
    knots <- .getTwoStagePowerKnots(unitBound, maximumInterimFutilityZ, curve)
    residual <- vapply(knots, .getTwoStagePowerResidual, numeric(1L),
        curve = curve, designPlan = designPlan, scenario = scenario)
    bestKnotIndex <- which.max(residual)
    tolerance <- 1e-10
    if (residual[bestKnotIndex] < -tolerance) {
        bestSampleSize <- (knots[bestKnotIndex] / unitBound)^2
        sizeLabel <- if (.isTrialDesignPlanSurvival(designPlan)) {
            " events"
        } else {
            ""
        }
        stopConflictingArguments("Target power ", target,
            " cannot be reached for alternative ", scenario$alternative,
            ". Maximum power is approximately ", signif(target + residual[bestKnotIndex], 8),
            " at N = ", signif(bestSampleSize, 8), sizeLabel, ".",
            functionName = scenario$functionName,
            parameter = "futilityBounds",
            value = designPlan$.design$futilityBounds,
            relatedParameter = scenario$parameter,
            relatedValue = scenario$alternative,
            constraint = "target power attainable in the admissible sample size range",
            context = list(targetPower = target, maximumPower = target + residual[bestKnotIndex],
                bestN = bestSampleSize,
                minimumN = 1, maximumN = limit$maximum),
            diagnosticId = "futility.sample_size_target_unreachable")
    }
    residual[abs(residual) <= tolerance] <- 0
    roots <- numeric()
    for (crossingIndex in which(utils::head(residual, -1L) * utils::tail(residual, -1L) < 0)) {
        root <- .getOneDimensionalRoot(.getTwoStagePowerResidual, curve = curve,
            designPlan = designPlan, scenario = scenario,
            lower = knots[crossingIndex], upper = knots[crossingIndex + 1L], tolerance = 1e-12,
            callingFunctionInformation = curve$functionName)
        if (!is.finite(root)) {
            .stopTwoStagePowerResolution(curve)
        }
        roots <- c(roots, root)
    }
    # Keep isolated contacts as zero-width intervals. Merge neighboring
    # segments only if their shared endpoint also attains the target.
    points <- sort(unique(c(knots, roots)))
    attainsTarget <- points %in% c(knots[residual >= 0], roots)
    runs <- rle(attainsTarget)
    ends <- cumsum(runs$lengths)[runs$values]
    starts <- ends - runs$lengths[runs$values] + 1L
    return(data.frame(lower = (points[starts] / unitBound)^2, upper = (points[ends] / unitBound)^2,
        upperAtDesignLimit = points[ends] == maximumInterimFutilityZ))
}
