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

#' @include f_design_plan_multistage_futility.R
NULL

#'
#' @title
#' Get Directed Means Futility Effects
#'
#' @description
#' Returns the enabled futility limits in the rejection direction, centering
#' treatment effects at the null value.
#'
#' @noRd
#'
.getMeansTDirectedEffects <- function(designPlan) {
    design <- designPlan$.design
    directedEffects <- design$futilityBounds[is.na(design$futilityStops) | design$futilityStops]
    if (design$futilityBoundsScale == "treatmentEffect") {
        directedEffects <- directedEffects - designPlan$thetaH0
        if (!.getDirectionUpper(designPlan)) {
            directedEffects <- -directedEffects
        }
    }
    return(directedEffects)
}

#'
#' @title
#' Get Means Futility Bounds at a Sample Size
#'
#' @description
#' Updates the planning information and obtains the directed Z bounds at the
#' candidate sample size.
#'
#' @noRd
#'
.getMeansTBoundsAtSize <- function(sampleSize, designPlan) {
    .setSampleSizeFutilityInformation(designPlan, sampleSize)
    return(as.numeric(.getDirectedPlanFutilityBounds(designPlan)))
}

#'
#' @title
#' Find the Means t Sample Size Limit
#'
#' @description
#' Brackets and bisects the largest admissible sample size. At a positive
#' directed effect, both its standardized value and the Student CDF at
#' positive arguments increase with cumulative sample size.
#'
#' @noRd
#'
.getMeansTSampleSizeLimit <- function(designPlan, scenario, minimum, target) {
    maximumFutilityBounds <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE,
        utils::head(.getCriticalValues(designPlan$.design), -1L) - 0.01)
    lowerSampleSize <- minimum
    bounds <- .getMeansTBoundsAtSize(lowerSampleSize, designPlan)
    if (any(bounds > maximumFutilityBounds)) {
        limit <- list(stage = which.max(bounds - maximumFutilityBounds), maximum = minimum)
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    upperSampleSize <- lowerSampleSize * 2
    repeat {
        if (!is.finite(upperSampleSize)) {
            .stopMultistageResolution(scenario, sqrt(lowerSampleSize), sqrt(upperSampleSize))
        }
        bounds <- .getMeansTBoundsAtSize(upperSampleSize, designPlan)
        if (any(bounds > maximumFutilityBounds)) {
            break
        }
        lowerSampleSize <- upperSampleSize
        upperSampleSize <- 2 * upperSampleSize
    }
    while (upperSampleSize - lowerSampleSize > 8 * .Machine$double.eps * upperSampleSize) {
        midpoint <- lowerSampleSize + (upperSampleSize - lowerSampleSize) / 2
        bounds <- .getMeansTBoundsAtSize(midpoint, designPlan)
        if (any(bounds > maximumFutilityBounds)) {
            upperSampleSize <- midpoint
        } else {
            lowerSampleSize <- midpoint
        }
    }
    return(list(maximum = max(minimum, lowerSampleSize * (1 - 16 * .Machine$double.eps)),
        stage = which.max(bounds - maximumFutilityBounds)))
}

#'
#' @title
#' Evaluate Means t Search Points
#'
#' @description
#' Computes futility bounds and adjusted Z shifts for each sample size. Under
#' fixed allocation the Wald boundary scales exactly with the square root of
#' the total sample size.
#'
#' @param sampleSizes Total sample sizes at which to evaluate the curve.
#'
#' @noRd
#'
.getMeansTSearchPoints <- function(sampleSizes, curve) {
    designPlan <- curve$designPlan
    designPlan$maxNumberOfSubjects <- sampleSizes
    designPlan$numberOfSubjects <- outer(curve$rates, sampleSizes)
    if (is.null(curve$waldReference)) {
        # getFutilityBounds converts all sample sizes in one stage-by-scenario matrix.
        bounds <- .getDirectedPlanFutilityBounds(designPlan)
    } else {
        waldReference <- curve$waldReference
        bounds <- outer(waldReference$bounds, sqrt(sampleSizes / waldReference$n))
        bounds[waldReference$disabled, ] <- C_FUTILITY_BOUNDS_DEFAULT
    }
    zShifts <- outer(sqrt(curve$rates), .getMeansPowerDrift(designPlan) * sqrt(sampleSizes))
    if (any(!is.finite(c(bounds, zShifts)))) {
        .stopMultistageResolution(curve$scenario, sqrt(min(sampleSizes)), sqrt(max(sampleSizes)))
    }
    points <- vector("list", length(sampleSizes))
    for (sampleSizeIndex in seq_along(sampleSizes)) {
        points[[sampleSizeIndex]] <- list(
            n = sampleSizes[sampleSizeIndex],
            bounds = bounds[, sampleSizeIndex],
            shift = zShifts[, sampleSizeIndex]
        )
    }
    return(points)
}

#'
#' @title
#' Evaluate a Means t Power Envelope
#'
#' @description
#' Computes rejection probability with centered continuation bounds while
#' preserving the disabled futility sentinel.
#'
#' @noRd
#'
.getMeansTPowerEnvelope <- function(futilityBounds, zShift, efficacyBounds, curve) {
    centeredFutilityBounds <- futilityBounds - utils::head(zShift, -1L)
    centeredFutilityBounds[futilityBounds <= C_FUTILITY_BOUNDS_DEFAULT] <- C_FUTILITY_BOUNDS_DEFAULT
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(centeredFutilityBounds, C_FUTILITY_BOUNDS_DEFAULT), efficacyBounds), curve$rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[curve$efficacy]))
}

#'
#' @title
#' Classify a Means t Power Interval
#'
#' @description
#' Uses endpoint continuation thresholds to bound power throughout the
#' interval. With fixed allocation, increasing sample size increases degrees
#' of freedom and the adjusted Z shift for a favorable alternative. An
#' ignored efficacy crossing removes a path, reversing the ordering of its
#' upper threshold.
#'
#' @param left,right Evaluated search points at the sample size endpoints.
#'
#' @return `-1L` below target, `1L` above target, `0L` for a crossing
#' bracket, or `NA_integer_` when further subdivision is needed.
#'
#' @noRd
#'
.classifyMeansTPowerInterval <- function(left, right, curve) {
    if (any(right$shift < left$shift - 1e-12)) {
        .stopMultistageResolution(curve$scenario, sqrt(left$n), sqrt(right$n))
    }
    efficacyBoundsAtLeft <- curve$critical - left$shift
    efficacyBoundsAtRight <- curve$critical - right$shift
    efficacyBoundsForUpperPower <- ifelse(curve$efficacy, efficacyBoundsAtRight, efficacyBoundsAtLeft)
    efficacyBoundsForLowerPower <- ifelse(curve$efficacy, efficacyBoundsAtLeft, efficacyBoundsAtRight)
    # Each directed boundary moves away from zero as its information grows.
    smallerFutilityBounds <- pmin(left$bounds, right$bounds)
    largerFutilityBounds <- pmax(left$bounds, right$bounds)
    upperPower <- .getMeansTPowerEnvelope(smallerFutilityBounds, right$shift,
        efficacyBoundsForUpperPower, curve)
    lowerPower <- 0
    if (all(largerFutilityBounds - utils::head(left$shift, -1L) <
            utils::head(efficacyBoundsForLowerPower, -1L))) {
        lowerPower <- .getMeansTPowerEnvelope(largerFutilityBounds, left$shift,
            efficacyBoundsForLowerPower, curve)
    }
    if (!is.finite(upperPower) || !is.finite(lowerPower) || lowerPower > upperPower + 1e-12) {
        .stopMultistageResolution(curve$scenario, sqrt(left$n), sqrt(right$n))
    }
    if (upperPower < curve$target - 1e-14) {
        return(-1L)
    } else if (lowerPower > curve$target + 1e-14) {
        return(1L)
    } else if (right$n - left$n <= 1e-10 * right$n) {
        return(0L)
    }
    return(NA_integer_)
}

#'
#' @title
#' Evaluate the Means t Power Residual at a Search Point
#'
#' @description
#' Returns the rejection probability minus target power at a precomputed
#' sample size.
#'
#' @noRd
#'
.getMeansTPointResidual <- function(point, curve) {
    return(.getMeansTPowerEnvelope(point$bounds, point$shift, curve$critical - point$shift,
        curve) - curve$target)
}

#'
#' @title
#' Evaluate the Means t Power Residual at a Sample Size
#'
#' @description
#' Computes the search point and returns power minus target power at that
#' size.
#'
#' @noRd
#'
.getMeansTPowerResidualAtSize <- function(sampleSize, curve) {
    point <- .getMeansTSearchPoints(sampleSize, curve)[[1L]]
    return(.getMeansTPointResidual(point, curve))
}

#'
#' @title
#' Bracket Means t Target Power Crossings
#'
#' @description
#' Treats adjacent undecided cells as one bracket when they meet the sample
#' size resolution and contain a single sign change. Refining each cell
#' further can amplify numerical noise in the noncentral t CDF.
#'
#' @noRd
#'
.bracketMeansTCrossings <- function(status, lower, upper, left, right, curve) {
    undecided <- which(is.na(status))
    if (length(undecided) == 0L) {
        return(status)
    }
    cells <- undecided[order(lower[undecided])]
    groups <- cumsum(c(TRUE, lower[cells[-1L]] != upper[utils::head(cells, -1L)]))
    for (indices in split(cells, groups)) {
        firstCell <- indices[1L]
        lastCell <- utils::tail(indices, 1L)
        if (upper[lastCell] - lower[firstCell] > 1e-7 * upper[lastCell]) {
            next
        }
        points <- c(left[indices], right[lastCell])
        signs <- sign(vapply(points, .getMeansTPointResidual, numeric(1L), curve = curve))
        if (all(is.finite(signs)) && signs[1L] * utils::tail(signs, 1L) < 0 &&
                length(rle(signs[signs != 0])$values) == 2L) {
            status[indices] <- 0L
        }
    }
    return(status)
}

#'
#' @title
#' Partition the Means t Power Curve
#'
#' @description
#' Subdivides the sample size range into pieces above or below target power
#' and brackets for target crossings.
#'
#' @noRd
#'
.partitionMeansTPower <- function(minimum, maximum, curve) {
    endpoints <- .getMeansTSearchPoints(c(minimum, maximum), curve)
    leftPoints <- endpoints[1L]
    rightPoints <- endpoints[2L]
    pieces <- list()
    # More analyses can produce shallow crossings requiring more subdivisions.
    remainingEvaluations <- max(8192L, 4096L * length(curve$rates))
    repeat {
        lowerSampleSizes <- vapply(leftPoints, "[[", numeric(1L), "n")
        upperSampleSizes <- vapply(rightPoints, "[[", numeric(1L), "n")
        remainingEvaluations <- remainingEvaluations - length(leftPoints)
        if (remainingEvaluations < 0L) {
            .stopMultistageResolution(curve$scenario, sqrt(min(lowerSampleSizes)), sqrt(max(upperSampleSizes)))
        }
        status <- vapply(seq_along(leftPoints), function(pieceIndex) {
            return(.classifyMeansTPowerInterval(leftPoints[[pieceIndex]], rightPoints[[pieceIndex]], curve))
        }, integer(1L))
        status <- .bracketMeansTCrossings(status, lowerSampleSizes, upperSampleSizes, leftPoints,
            rightPoints, curve)
        needsSubdivision <- is.na(status)
        pieces[[length(pieces) + 1L]] <- data.frame(left = lowerSampleSizes[!needsSubdivision],
            right = upperSampleSizes[!needsSubdivision], status = status[!needsSubdivision])
        if (!any(needsSubdivision)) {
            break
        }
        midpoints <- .getMeansTSearchPoints(sqrt(lowerSampleSizes[needsSubdivision]) *
            sqrt(upperSampleSizes[needsSubdivision]), curve)
        leftPoints <- c(leftPoints[needsSubdivision], midpoints)
        rightPoints <- c(midpoints, rightPoints[needsSubdivision])
    }
    result <- do.call(rbind, pieces)
    return(result[order(result$left), , drop = FALSE])
}

#'
#' @title
#' Split Means t Search Ranges at Futility Switches
#'
#' @description
#' Splits the search at adjoining representable sample sizes around each
#' switch to the fixed lower integration limit in the one-sided probability
#' recursion.
#'
#' @noRd
#'
.getMeansTSearchRanges <- function(designPlan, minimum, maximum) {
    ranges <- data.frame(lower = minimum, upper = maximum)
    if (!any(.getMeansTDirectedEffects(designPlan) < 0)) {
        return(ranges)
    }
    threshold <- C_FUTILITY_BOUNDS_DEFAULT
    lowerSizeBounds <- .getMeansTBoundsAtSize(minimum, designPlan)
    upperSizeBounds <- .getMeansTBoundsAtSize(maximum, designPlan)
    stages <- which(lowerSizeBounds > threshold & upperSizeBounds <= threshold)
    if (!length(stages)) {
        return(ranges)
    }
    switches <- lapply(stages, function(stage) {
        left <- minimum
        right <- maximum
        repeat {
            middle <- left + (right - left) / 2
            if (middle == left || middle == right) {
                break
            }
            if (.getMeansTBoundsAtSize(middle, designPlan)[stage] <= threshold) {
                right <- middle
            } else {
                left <- middle
            }
        }
        return(data.frame(before = left, after = right))
    })
    switches <- unique(do.call(rbind, switches))
    switches <- switches[order(switches$after), ]
    return(data.frame(lower = c(minimum, switches$after), upper = c(switches$before, maximum)))
}

#'
#' @title
#' Find Means t Target Power Intervals in a Range
#'
#' @description
#' Solves for crossings within one continuous search range and verifies the
#' resulting interval endpoints.
#'
#' @noRd
#'
.getMeansTTargetIntervalsInRange <- function(minimum, maximum, curve) {
    scenario <- curve$scenario
    if (minimum == maximum) {
        point <- .getMeansTSearchPoints(minimum, curve)[[1L]]
        interval <- data.frame(lower = minimum, upper = maximum)
        return(interval[.getMeansTPointResidual(point, curve) >= 0, , drop = FALSE])
    }
    pieces <- .partitionMeansTPower(minimum, maximum, curve)
    runs <- rle(pieces$status)
    if (any(utils::head(runs$values, -1L) * utils::tail(runs$values, -1L) < 0)) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(maximum))
    }
    ends <- cumsum(runs$lengths)
    starts <- ends - runs$lengths + 1L
    intervalStarts <- numeric()
    intervalEnds <- numeric()
    if (runs$values[1L] == 1L) {
        intervalStarts <- minimum
    }
    for (runIndex in which(runs$values == 0L)) {
        lowerBracket <- pieces$left[starts[runIndex]]
        upperBracket <- pieces$right[ends[runIndex]]
        # A log/exp round trip can move the endpoint to the opposite side
        # of the sentinel switch, even with adjacent representable sizes.
        bracketResiduals <- vapply(c(lowerBracket, upperBracket), .getMeansTPowerResidualAtSize,
            numeric(1L), curve = curve)
        if (upperBracket - lowerBracket > 1e-7 * upperBracket || !all(is.finite(bracketResiduals)) ||
            all(bracketResiduals == 0) || bracketResiduals[1L] * bracketResiduals[2L] > 0) {
            .stopMultistageResolution(scenario, sqrt(lowerBracket), sqrt(upperBracket))
        }
        crossing <- .getOneDimensionalRoot(.getMeansTPowerResidualAtSize, curve = curve,
            lower = lowerBracket, upper = upperBracket, tolerance = 1e-13,
            callingFunctionInformation = scenario$functionName)
        if (!is.finite(crossing)) {
            .stopMultistageResolution(scenario, sqrt(lowerBracket), sqrt(upperBracket))
        }
        crossingSampleSize <- max(lowerBracket, min(upperBracket, crossing))
        if (bracketResiduals[2L] > bracketResiduals[1L]) {
            intervalStarts <- c(intervalStarts, crossingSampleSize)
        } else {
            if (runIndex == 1L) {
                intervalStarts <- minimum
            }
            intervalEnds <- c(intervalEnds, crossingSampleSize)
        }
    }
    if (length(intervalStarts) == 0L) {
        return(data.frame(lower = numeric(), upper = numeric()))
    }
    if (length(intervalEnds) < length(intervalStarts)) {
        intervalEnds <- c(intervalEnds, maximum)
    }
    if (length(intervalStarts) != length(intervalEnds) || any(intervalStarts > intervalEnds) ||
            any(utils::head(intervalEnds, -1L) >= utils::tail(intervalStarts, -1L))) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(maximum))
    }
    intervals <- data.frame(lower = intervalStarts, upper = intervalEnds)
    endpoints <- unique(c(intervalStarts, intervalEnds))
    residual <- vapply(.getMeansTSearchPoints(endpoints, curve), .getMeansTPointResidual,
        numeric(1L), curve = curve)
    interior <- endpoints > minimum & endpoints < maximum
    if (any(!is.finite(residual) | residual < -1e-9 | (interior & abs(residual) > 1e-9))) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(maximum))
    }
    return(intervals)
}

#'
#' @title
#' Find the Start of the Means t Attainable Tail
#'
#' @description
#' Bounds rejection at each enabled analysis by subtracting marginal
#' probabilities of earlier futility stops and uncredited efficacy crossings.
#'
#' @noRd
#'
.getMeansTOpenTailSearchEnd <- function(curve, minimum) {
    designPlan <- curve$designPlan
    effect <- .getMeansStandardizedEffect(designPlan)
    alpha <- designPlan$.design$alpha / designPlan$.design$sided
    criticalZ <- .getOneMinusQNorm(alpha)
    rootInformationRates <- sqrt(curve$rates)
    maximumShift <- (criticalZ - C_QNORM_MINIMUM) * rootInformationRates
    ignoredEarlyEfficacy <- !utils::head(curve$efficacy, -1L)
    ignoredEfficacyLoss <- ignoredEarlyEfficacy * stats::pnorm(pmin(C_UPPER_BOUNDS_DEFAULT,
        utils::head(curve$critical - maximumShift, -1L)), lower.tail = FALSE)
    sampleSize <- minimum
    repeat {
        degreesOfFreedom <- .getMeansTDegreesOfFreedom(designPlan, sampleSize)
        failureProbabilityBound <- .getMeansTFailureProbabilityBound(effect * sqrt(sampleSize),
            degreesOfFreedom, stats::qt(1 - alpha, degreesOfFreedom))
        shift <- (criticalZ - .getQNorm(failureProbabilityBound)) * rootInformationRates
        bounds <- .getMeansTBoundsAtSize(sampleSize, designPlan)
        # A negative raw limit can switch to the unshifted sentinel. The
        # integration grid also clips centered limits at this same value.
        lower <- pmax(C_FUTILITY_BOUNDS_DEFAULT, bounds - utils::head(shift, -1L))
        losses <- c(0, cumsum(stats::pnorm(lower) + ignoredEfficacyLoss))
        upper <- pmax(C_FUTILITY_BOUNDS_DEFAULT, curve$critical - shift)
        powerFloor <- stats::pnorm(upper, lower.tail = FALSE) - losses
        if (any(powerFloor[curve$efficacy] > curve$target + 1e-12)) {
            return(sampleSize)
        }
        if (!is.finite(2 * sampleSize) || (all(shift == maximumShift) &&
                all(lower[bounds < 0] == C_FUTILITY_BOUNDS_DEFAULT))) {
            .stopMultistageResolution(curve$scenario, sqrt(sampleSize), Inf)
        }
        sampleSize <- 2 * sampleSize
    }
}

#'
#' @title
#' Plan Means t Sample Size by Power Intervals
#'
#' @description
#' Searches the feasible ranges, joins adjacent attainable intervals and
#' verifies the first admissible sample size.
#'
#' @noRd
#'
.getMeansTIntervalPlan <- function(designPlan, scenario, minimum, target) {
    design <- designPlan$.design
    curve <- list(designPlan = designPlan, scenario = scenario,
        rates = design$informationRates, target = target,
        critical = .getCriticalValues(design),
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(design, rep(1, design$kMax)) == 1)
    if (design$futilityBoundsScale == "effectEstimate" && !any(.getMeansTDirectedEffects(designPlan) < 0)) {
        curve$waldReference <- list(n = minimum, bounds = .getMeansTBoundsAtSize(minimum, designPlan),
            disabled = !is.na(design$futilityStops) & !design$futilityStops)
    }
    openTail <- all(.getMeansTDirectedEffects(designPlan) <= 0)
    if (openTail) {
        limit <- list(maximum = Inf)
        searchEnd <- .getMeansTOpenTailSearchEnd(curve, minimum)
    } else {
        limit <- .getMeansTSampleSizeLimit(designPlan, scenario, minimum, target)
        searchEnd <- limit$maximum
    }
    ranges <- .getMeansTSearchRanges(designPlan, minimum, searchEnd)
    intervals <- NULL
    for (rangeIndex in seq_len(nrow(ranges))) {
        rangeIntervals <- .getMeansTTargetIntervalsInRange(ranges$lower[rangeIndex],
            ranges$upper[rangeIndex], curve)
        if (!nrow(rangeIntervals)) {
            next
        }
        # Merge adjacent attainable ranges on opposite sides of a switch.
        if (rangeIndex > 1L && NROW(intervals) > 0L &&
                utils::tail(intervals$upper, 1L) == ranges$upper[rangeIndex - 1L] &&
                    rangeIntervals$lower[1L] == ranges$lower[rangeIndex]) {
            intervals$upper[nrow(intervals)] <- rangeIntervals$upper[1L]
            rangeIntervals <- rangeIntervals[-1L, , drop = FALSE]
        }
        intervals <- rbind(intervals, rangeIntervals)
    }
    if (openTail) {
        if (NROW(intervals) == 0L || utils::tail(intervals$upper, 1L) != searchEnd) {
            .stopMultistageResolution(scenario, sqrt(searchEnd), Inf)
        }
        intervals$upper[nrow(intervals)] <- Inf
    }
    if (NROW(intervals) == 0L) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    intervals$upperAtDesignLimit <- is.finite(limit$maximum) & intervals$upper == limit$maximum
    selectedSampleSize <- intervals$lower[1L]
    return(.getVerifiedSampleSizeFutilityResult(designPlan, scenario, selectedSampleSize,
        intervals, limit, target,
        minimum = ranges$lower[findInterval(selectedSampleSize, ranges$lower)]))
}
