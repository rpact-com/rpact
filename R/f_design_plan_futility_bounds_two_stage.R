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

# x is the directed interim futility Z value, proportional to sqrt(N).
# In centered bivariate normal coordinates, let L and U bound continuation
# at look 1 and V denote final efficacy. Power is P(L < X < U, Y >= V)
# plus P(X >= U) when early efficacy is enabled. Differentiate the three
# moving edges. Each density and conditional probability below is bounded
# over the whole interval; their products therefore enclose the derivative.
.normalDensityRange <- function(z) {
    closest <- max(min(z), -max(z), 0)
    return(stats::dnorm(c(max(abs(z)), closest)))
}

.twoStagePowerDerivativeRange <- function(x, curve) {
    rho <- curve$rho
    sd <- curve$conditionalSD
    lower <- pmin(C_UPPER_BOUNDS_DEFAULT, (1 - curve$interimDrift) * x - curve$interimOffset)
    upper <- pmin(C_UPPER_BOUNDS_DEFAULT, curve$critical[1L] - curve$interimDrift * x - curve$interimOffset)
    final <- pmin(C_UPPER_BOUNDS_DEFAULT, pmax(C_FUTILITY_BOUNDS_DEFAULT,
        curve$critical[2L] - curve$finalDrift * x - curve$finalOffset))

    # First-look probabilities cap the upper tail. The second-look integration
    # additionally clips both ends of the continuation region from below.
    gridLower <- pmax(C_FUTILITY_BOUNDS_DEFAULT, lower)
    gridUpper <- pmax(C_FUTILITY_BOUNDS_DEFAULT, upper)
    interimDrift <- curve$interimDrift * (mean(upper) < C_UPPER_BOUNDS_DEFAULT)
    finalDrift <- curve$finalDrift * (mean(final) > C_FUTILITY_BOUNDS_DEFAULT && 
        mean(final) < C_UPPER_BOUNDS_DEFAULT)
    gain <- interimDrift * .normalDensityRange(upper)
    if (mean(upper) <= C_FUTILITY_BOUNDS_DEFAULT) {
        gain <- (as.integer(curve$earlyEfficacy) - 1) * rev(gain)
    } else if (curve$earlyEfficacy) {
        gain <- gain * stats::pnorm(range((final - rho * upper) / sd))
    } else {
        gain <- -rev(gain * stats::pnorm(range((rho * upper - final) / sd)))
    }
    loss <- (1 - curve$interimDrift) * .normalDensityRange(lower) * (mean(lower) < C_UPPER_BOUNDS_DEFAULT)
    if (mean(lower) > C_FUTILITY_BOUNDS_DEFAULT) {
        loss <- loss * stats::pnorm(range((rho * lower - final) / sd))
    }
    high <- stats::pnorm(range((gridUpper - rho * final) / sd))
    low <- stats::pnorm(range((gridLower - rho * final) / sd))
    finalGain <- finalDrift * .normalDensityRange(final) * pmax(0, high - rev(low))
    return(gain - rev(loss) + finalGain)
}

.stopTwoStagePowerResolution <- function(curve) {
    stopRuntimeIssue(
        "Could not resolve all target-power intervals for alternative ", curve$alternative, ".",
        functionName = curve$functionName, parameter = curve$parameter, 
        value = curve$alternative,
        constraint = "all target-power intervals numerically resolved",
        context = list(targetPower = curve$target), 
        diagnosticId = "futility.sample_size_interval_resolution")
}

# Return monotone pieces, and small neighborhoods of stationary points.
# On an unresolved piece the integral of |P'| bounds the power uncertainty.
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
    mid <- (left + right) / 2
    if (depth >= 60L || mid <= left || mid >= right) {
        .stopTwoStagePowerResolution(curve)
    }
    return(rbind(.partitionTwoStagePower(left, mid, curve, depth + 1L),
        .partitionTwoStagePower(mid, right, curve, depth + 1L)))
}

.getTwoStagePowerDerivative <- function(x, curve) {
    return(.twoStagePowerDerivativeRange(x, curve)[1L])
}

.getTwoStagePowerKnots <- function(left, right, curve) {
    clip <- c(C_FUTILITY_BOUNDS_DEFAULT, C_UPPER_BOUNDS_DEFAULT)
    breaks <- c((curve$interimOffset + clip) / (1 - curve$interimDrift),
        (curve$critical[1L] - curve$interimOffset - clip) / curve$interimDrift,
        (curve$critical[2L] - curve$finalOffset - clip) / curve$finalDrift)
    knots <- sort(unique(c(left, breaks[breaks > left & breaks < right], right)))
    extrema <- numeric()
    for (i in seq_len(length(knots) - 1L)) {
        pieces <- .partitionTwoStagePower(knots[i], knots[i + 1L], curve)
        runs <- rle(pieces$direction)
        ends <- cumsum(runs$lengths)
        for (j in which(runs$values == 0L)) {
            rows <- seq.int(ends[j] - runs$lengths[j] + 1L, ends[j])
            if (sum(pieces$uncertainty[rows]) > 1e-11) {
                .stopTwoStagePowerResolution(curve)
            }
            lo <- pieces$left[rows[1L]]
            hi <- pieces$right[ends[j]]
            point <- (lo + hi) / 2
            if (.getTwoStagePowerDerivative(lo, curve) * .getTwoStagePowerDerivative(hi, curve) < 0) {
                point <- .getOneDimensionalRoot(.getTwoStagePowerDerivative, curve = curve,
                    lower = lo, upper = hi, tolerance = 1e-14, callingFunctionInformation = curve$functionName)
                if (!is.finite(point)) {
                    .stopTwoStagePowerResolution(curve)
                }
            }
            extrema <- c(extrema, point)
        }
        # A stationary point can coincide exactly with a subdivision boundary.
        adjacent <- which(utils::head(pieces$direction, -1L) * utils::tail(pieces$direction, -1L) < 0)
        extrema <- c(extrema, pieces$right[adjacent])
    }
    return(sort(unique(c(knots, extrema))))
}

.getTwoStagePowerResidual <- function(x, curve, designPlan, scenario) {
    n <- max(1, (x / curve$unitBound)^2)
    return(.getSampleSizePowerResidual(log(n), designPlan, scenario, curve$target))
}

.getTwoStageTargetIntervals <- function(designPlan, scenario, unitBound, limit, target) {
    rho <- sqrt(designPlan$.design$informationRates[1L])
    drift <- scenario$slope / unitBound
    curve <- list(unitBound = unitBound, target = target, alternative = scenario$alternative,
        rho = rho, conditionalSD = sqrt(1 - designPlan$.design$informationRates[1L]), 
        critical = .getCriticalValues(designPlan$.design),
        interimDrift = rho * drift, finalDrift = drift,
        interimOffset = rho * scenario$correction, finalOffset = scenario$correction,
        functionName = scenario$functionName, parameter = scenario$parameter,
        earlyEfficacy = .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, c(1, 1))[1L] == 1)
    if (!is.finite(limit$maximum) || !is.finite(curve$finalDrift)) {
        .stopTwoStagePowerResolution(curve)
    }
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    right <- max(unitBound, sqrt(limit$maximum) * unitBound * (1 - 16 * .Machine$double.eps))
    knots <- .getTwoStagePowerKnots(unitBound, right, curve)
    residual <- vapply(knots, .getTwoStagePowerResidual, numeric(1L), 
        curve = curve, designPlan = designPlan, scenario = scenario)
    best <- which.max(residual)
    tolerance <- 1e-10
    if (residual[best] < -tolerance) {
        bestN <- (knots[best] / unitBound)^2
        sizeLabel <- if (.isTrialDesignPlanSurvival(designPlan)) {
            " events"
        } else {
            ""
        }
        stopConflictingArguments("Target power ", target, 
            " cannot be reached for alternative ", scenario$alternative,
            ". Maximum power is approximately ", signif(target + residual[best], 8), 
            " at N = ", signif(bestN, 8), sizeLabel, ".",
            functionName = scenario$functionName, 
            parameter = "futilityBounds", 
            value = designPlan$.design$futilityBounds,
            relatedParameter = scenario$parameter, 
            relatedValue = scenario$alternative,
            constraint = "target power attainable in the admissible sample size range",
            context = list(targetPower = target, maximumPower = target + residual[best], bestN = bestN,
                minimumN = 1, maximumN = limit$maximum), 
            diagnosticId = "futility.sample_size_target_unreachable")
    }
    residual[abs(residual) <= tolerance] <- 0
    roots <- numeric()
    for (i in which(utils::head(residual, -1L) * utils::tail(residual, -1L) < 0)) {
        root <- .getOneDimensionalRoot(.getTwoStagePowerResidual, curve = curve, 
            designPlan = designPlan, scenario = scenario,
            lower = knots[i], upper = knots[i + 1L], tolerance = 1e-12, 
            callingFunctionInformation = curve$functionName)
        if (!is.finite(root)) {
            .stopTwoStagePowerResolution(curve)
        }
        roots <- c(roots, root)
    }
    # Keep isolated contacts as zero-width intervals. Merge neighboring
    # segments only if their shared endpoint also attains the target.
    points <- sort(unique(c(knots, roots)))
    meets <- points %in% c(knots[residual >= 0], roots)
    runs <- rle(meets)
    ends <- cumsum(runs$lengths)[runs$values]
    starts <- ends - runs$lengths[runs$values] + 1L
    return(data.frame(lower = (points[starts] / unitBound)^2, upper = (points[ends] / unitBound)^2,
        upperAtDesignLimit = points[ends] == right))
}
