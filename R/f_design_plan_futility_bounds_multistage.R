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

#' @include f_design_plan_two_stage_futility.R
NULL

#'
#' @title
#' Evaluate the Multistage Power Residual
#'
#' @description
#' Evaluates rejection probability minus target power at the square root of
#' the total sample size. Uses the same clipping, efficacy mask and one-sided
#' probability recursion as `getPowerAndAverageSampleNumber()`.
#'
#' @param rootSampleSize The square root of the total sample size.
#' @param curve The centered boundaries, information rates and target for
#'   this scenario.
#'
#' @noRd
#'
.getMultistageResidual <- function(rootSampleSize, curve) {
    futilityBounds <- utils::head(curve$lowerIntercept + curve$lowerSlope * rootSampleSize, -1L)
    futilityBounds[curve$disabled] <- C_FUTILITY_BOUNDS_DEFAULT
    efficacyBounds <- curve$upperIntercept - curve$drift * rootSampleSize
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(futilityBounds, C_FUTILITY_BOUNDS_DEFAULT), efficacyBounds), curve$rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[curve$efficacy]) - curve$target)
}

#'
#' @title
#' Report a Multistage Resolution Failure
#'
#' @description
#' Reports the sample size range in which the search could not resolve the
#' target-power intervals.
#'
#' @noRd
#'
.stopMultistageResolution <- function(curve, lowerRootSampleSize, upperRootSampleSize) {
    stopRuntimeIssue("Could not resolve all target-power intervals for alternative ", curve$alternative, ".",
        functionName = curve$functionName, parameter = curve$parameter, value = curve$alternative,
        constraint = "all target-power intervals numerically resolved",
        context = list(targetPower = curve$target, minimumN = lowerRootSampleSize^2,
            maximumN = upperRootSampleSize^2),
        diagnosticId = "futility.sample_size_interval_resolution")
}

#'
#' @title
#' Describe Local Quadrature Panels
#'
#' @description
#' Computes panel widths and signed edge slopes between clipping points,
#' where each quadrature node is affine in the square root of the sample
#' size.
#'
#' @noRd
#'
.getMultistageLocalPanels <- function(midpoint, curve) {
    lowerSlope <- curve$lowerSlope
    lowerSlope[c(curve$disabled, TRUE)] <- 0
    lowerEdges <- curve$lowerIntercept + lowerSlope * midpoint
    lowerEdges[c(curve$disabled, TRUE)] <- C_FUTILITY_BOUNDS_DEFAULT
    upperEdges <- curve$upperIntercept - curve$drift * midpoint
    upperSlope <- -curve$drift
    lowerClip <- C_FUTILITY_BOUNDS_DEFAULT
    upperClip <- C_UPPER_BOUNDS_DEFAULT
    # The first marginal CDF is only clipped from above, before grid clipping.
    firstMarginalSpeed <- max(abs(c(lowerSlope[1L], upperSlope[1L])))
    lowerSlope[lowerEdges <= lowerClip | lowerEdges >= upperClip] <- 0
    upperSlope[upperEdges <= lowerClip | upperEdges >= upperClip] <- 0
    width <- pmin(upperClip, pmax(lowerClip, upperEdges)) - pmin(upperClip, pmax(lowerClip, lowerEdges))
    minimumEdgeSlope <- pmin(lowerSlope, upperSlope)
    maximumEdgeSlope <- pmax(lowerSlope, upperSlope)
    # Conditional Gaussian arguments use differences of consecutive nodes.
    # Common translation of the two panels therefore cancels in part.
    speed <- pmax(abs(maximumEdgeSlope - curve$rho * c(0, utils::head(minimumEdgeSlope, -1L))),
        abs(minimumEdgeSlope - curve$rho * c(0, utils::head(maximumEdgeSlope, -1L)))) / curve$sd
    speed[1L] <- max(speed[1L], firstMarginalSpeed)
    return(list(width = width, widthSlope = upperSlope - lowerSlope, speed = speed))
}

#'
#' @title
#' Bound Multistage Interpolation Error
#'
#' @description
#' Bounds the Chebyshev interpolation errors for power and its first two
#' derivatives. On a Bernstein ellipse, Gaussian densities and probabilities
#' grow by at most `exp((height * speed)^2 / 2)` relative to their real
#' bounds. The Newton-Cotes weights sum to the local complex panel width.
#'
#' @param midpoint Center of the clipping interval on the square-root sample
#'   size scale.
#' @param halfWidth Half the width of that interval.
#'
#' @noRd
#'
.getMultistageInterpolationError <- function(midpoint, halfWidth, curve) {
    panels <- .getMultistageLocalPanels(midpoint, curve)
    nodeCount <- length(curve$nodes)
    maximumSpeed <- max(panels$speed)
    if (maximumSpeed == 0) {
        return(c(0, 0, 0))
    }
    imaginarySemiaxis <- sqrt(nodeCount / sum((panels$speed / maximumSpeed)^2)) / maximumSpeed
    if (!is.finite(imaginarySemiaxis)) {
        return(rep(Inf, 3L))
    }
    axisRatio <- imaginarySemiaxis / halfWidth
    if (axisRatio < 1) {
        return(rep(Inf, 3L))
    }
    realSemiaxis <- sqrt(imaginarySemiaxis^2 + halfWidth^2)
    complexPanelWidths <- panels$width + realSemiaxis * abs(panels$widthSlope)
    gaussianGrowth <- exp((imaginarySemiaxis * panels$speed)^2 / 2)
    panelMassBounds <- complexPanelWidths * gaussianGrowth / (sqrt(2 * pi) * curve$sd)
    propagatedMass <- c(1, cumprod(utils::head(panelMassBounds, -1L)))
    cdfBounds <- propagatedMass * gaussianGrowth
    modulusBound <- 1 + sum(cdfBounds + c(1, 2 * utils::head(cdfBounds, -1L)))

    # Chebyshev coefficients satisfy |a_j| <= 2 M / ellipse^j. At the
    # Lobatto nodes, omitted modes alias to lower modes. Bound both terms
    # using ||T_j|| <= 1, ||T'_j|| <= j^2 and ||T''_j|| <= j^4.
    ellipseRadius <- axisRatio + sqrt(1 + axisRatio^2)
    derivativeExponents <- c(0, 2, 4)
    return(4 * modulusBound * ellipseRadius^(-nodeCount) * nodeCount^derivativeExponents /
        (1 - (1 + 1 / nodeCount)^derivativeExponents / ellipseRadius))
}

#'
#' @title
#' Find Multistage Power Search Knots
#'
#' @description
#' Subdivides a clipping interval until interpolation bounds can rule out
#' additional crossings or locate a possible interior extremum.
#'
#' @return Subdivision knots. Confirmed extrema carry the name `extremum`.
#'
#' @noRd
#'
.getMultistagePowerKnots <- function(lowerRootSampleSize, upperRootSampleSize, curve, depth = 0L) {
    curve$budget$remaining <- curve$budget$remaining - 1L
    if (curve$budget$remaining < 0L) {
        .stopMultistageResolution(curve, lowerRootSampleSize, upperRootSampleSize)
    }
    halfWidth <- (upperRootSampleSize - lowerRootSampleSize) / 2
    midpoint <- lowerRootSampleSize + halfWidth
    interpolationError <- .getMultistageInterpolationError(midpoint, halfWidth, curve)
    if (all(is.finite(interpolationError))) {
        residuals <- vapply(midpoint + halfWidth * curve$nodes, .getMultistageResidual,
            numeric(1L), curve = curve)
        coefficients <- as.vector(curve$transform %*% residuals)
        # Each DCT coefficient is a weighted sum with absolute weights <= 2.
        roundoff <- 128 * .Machine$double.eps
        magnitude <- abs(coefficients) + roundoff
        if (abs(coefficients[1L]) > sum(magnitude[-1L]) + roundoff + interpolationError[1L] + 1e-10) {
            return(numeric())
        }
        firstDerivativeWeights <- curve$degrees^2
        derivativeError <- sum(firstDerivativeWeights) * roundoff + interpolationError[2L]
        if (abs(coefficients[2L]) > sum((firstDerivativeWeights * abs(coefficients))[-(1:2)]) +
            derivativeError) {
            return(numeric())
        }
        secondDerivativeWeights <- firstDerivativeWeights * (firstDerivativeWeights - 1) / 3
        curvatureError <- sum(secondDerivativeWeights) * roundoff + interpolationError[3L]
        if (4 * abs(coefficients[3L]) > sum((secondDerivativeWeights * abs(coefficients))[-(1:3)]) +
            curvatureError) {
            # Strict curvature permits at most one extremum.
            derivativeCoefficients <- (firstDerivativeWeights * coefficients)[-1L]
            derivativeAtLower <- sum(derivativeCoefficients * (-1)^(curve$degrees[-1L] - 1L))
            derivativeAtUpper <- sum(derivativeCoefficients)
            if (min(derivativeAtLower, derivativeAtUpper) > derivativeError ||
                    max(derivativeAtLower, derivativeAtUpper) < -derivativeError) {
                return(numeric())
            }
            optimum <- stats::optimize(.getMultistageResidual, c(lowerRootSampleSize,
                upperRootSampleSize), curve = curve,
                maximum = coefficients[3L] < 0, tol = 1e-13)
            extremum <- unname(optimum[[1L]])
            if (derivativeAtLower * derivativeAtUpper < 0 &&
                    min(abs(derivativeAtLower), abs(derivativeAtUpper)) > derivativeError) {
                return(c(extremum = extremum))
            }
            # At an ambiguous endpoint, accept an interior extremum only
            # when its observed value improves on both ends beyond roundoff.
            endpointResiduals <- residuals[c(1L, length(residuals))]
            improvement <- if (coefficients[3L] < 0) {
                optimum$objective - max(endpointResiduals)
            } else {
                min(endpointResiduals) - optimum$objective
            }
            if (improvement > 128 * .Machine$double.eps) {
                return(c(extremum = extremum))
            }
            if (abs(optimum$objective) <= 1e-10) {
                .stopMultistageResolution(curve, lowerRootSampleSize, upperRootSampleSize)
            }
            return(extremum)
        }
    }
    if (!is.finite(midpoint) || midpoint <= lowerRootSampleSize || midpoint >= upperRootSampleSize ||
        depth >= 45L) {
        .stopMultistageResolution(curve, lowerRootSampleSize, upperRootSampleSize)
    }
    return(c(.getMultistagePowerKnots(lowerRootSampleSize, midpoint, curve, depth + 1L), midpoint,
        .getMultistagePowerKnots(midpoint, upperRootSampleSize, curve, depth + 1L)))
}

#'
#' @title
#' Find Multistage Clipping Breakpoints
#'
#' @description
#' Finds changes in the active quadrature bounds within a range on the
#' square-root sample size scale.
#'
#' @noRd
#'
.getMultistageBreaks <- function(curve, lowerRootSampleSize, upperRootSampleSize) {
    clippingBounds <- c(C_FUTILITY_BOUNDS_DEFAULT, C_UPPER_BOUNDS_DEFAULT)
    breaks <- C_FUTILITY_BOUNDS_DEFAULT / curve$unitBounds
    for (boundary in clippingBounds) {
        breaks <- c(breaks, (curve$upperIntercept - boundary) / curve$drift,
            utils::head((boundary - curve$lowerIntercept) / curve$lowerSlope, -1L))
    }
    interiorBreaks <- breaks[is.finite(breaks) & breaks > lowerRootSampleSize & breaks < upperRootSampleSize]
    return(sort(unique(c(lowerRootSampleSize, interiorBreaks, upperRootSampleSize))))
}

#'
#' @title
#' Find Multistage Target Power Intervals
#'
#' @description
#' Finds and verifies sample size intervals attaining target power for three
#' or more analyses with potentially nonmonotone power.
#'
#' @param unitBounds Directed futility Z bounds at unit sample size or event count.
#'
#' @noRd
#'
.getMultistageTargetIntervals <- function(designPlan, scenario, unitBounds, limit, target) {
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    informationRates <- designPlan$.design$informationRates
    degrees <- 0:16
    angles <- pi * degrees / max(degrees)
    nodes <- cos(angles)
    transform <- 2 * cos(outer(degrees, angles)) / max(degrees)
    endpointIndices <- c(1L, length(nodes))
    transform[endpointIndices, ] <- transform[endpointIndices, ] / 2
    transform[, endpointIndices] <- transform[, endpointIndices] / 2
    # In centered Z coordinates the rate variance correction shifts each
    # active boundary by a stage-specific constant. The disabled-bound test
    # and the admissible design limit still use the uncentered unit bounds.
    drift <- scenario$slope * sqrt(informationRates)
    offset <- scenario$correction * sqrt(informationRates)
    curve <- c(scenario, list(rates = informationRates, unitBounds = unitBounds, target = target,
        upperIntercept = .getCriticalValues(designPlan$.design) - offset, drift = drift,
        lowerIntercept = -offset, lowerSlope = c(unitBounds, 0) - drift,
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, rep(1,
            length(informationRates))) == 1,
        nodes = nodes, degrees = degrees, transform = transform,
        rho = sqrt(c(0, utils::head(informationRates, -1L)) / informationRates),
        sd = sqrt(c(informationRates[1L], diff(informationRates)) / informationRates)))
    curve$budget <- new.env(parent = emptyenv())
    curve$budget$remaining <- 4096L
    right <- max(1, sqrt(limit$maximum) * (1 - 16 * .Machine$double.eps))
    if (!is.finite(right)) {
        .stopMultistageResolution(curve, 1, right)
    }
    breaks <- .getMultistageBreaks(curve, 1, right)
    points <- numeric()
    residual <- numeric()
    previousEnd <- NULL
    for (pieceIndex in seq_len(max(1L, length(breaks) - 1L))) {
        pieceStart <- breaks[pieceIndex]
        pieceEnd <- breaks[min(pieceIndex + 1L, length(breaks))]
        curve$disabled <- unitBounds * ((pieceStart + pieceEnd) / 2) <= C_FUTILITY_BOUNDS_DEFAULT
        interiorKnots <- numeric()
        if (pieceEnd > pieceStart) {
            interiorKnots <- .getMultistagePowerKnots(pieceStart, pieceEnd, curve)
        }
        extrema <- interiorKnots[names(interiorKnots) == "extremum"]
        knots <- sort(unique(c(pieceStart, unname(interiorKnots), pieceEnd)))
        knotResiduals <- vapply(knots, .getMultistageResidual, numeric(1L), curve = curve)
        knotResiduals[knots %in% c(extrema, 1, right) & abs(knotResiduals) <= 1e-10] <- 0
        if (!is.null(previousEnd) && (previousEnd >= 0) != (knotResiduals[1L] >= 0)) {
            # The numeric disabled-bound convention can cause a jump at -6.
            # An open endpoint cannot be represented by targetPowerIntervals.
            .stopMultistageResolution(curve, pieceStart, pieceStart)
        }
        crossingIndices <- which(utils::head(knotResiduals, -1L) * utils::tail(knotResiduals, -1L) < 0)
        roots <- numeric(length(crossingIndices))
        for (crossingIndex in seq_along(crossingIndices)) {
            knotIndex <- crossingIndices[crossingIndex]
            roots[crossingIndex] <- .getOneDimensionalRoot(.getMultistageResidual, curve = curve,
                lower = knots[knotIndex], upper = knots[knotIndex + 1L], tolerance = 1e-12,
                callingFunctionInformation = scenario$functionName)
            if (!is.finite(roots[crossingIndex])) {
                .stopMultistageResolution(curve, knots[knotIndex], knots[knotIndex + 1L])
            }
        }
        points <- c(points, knots, roots)
        residual <- c(residual, knotResiduals, rep(0, length(roots)))
        previousEnd <- utils::tail(knotResiduals, 1L)
    }
    indices <- order(points)
    points <- points[indices]
    runs <- rle(residual[indices] >= 0)
    runEnds <- cumsum(runs$lengths)[runs$values]
    if (length(runEnds) == 0L) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    starts <- runEnds - runs$lengths[runs$values] + 1L
    intervals <- data.frame(lower = points[starts]^2, upper = points[runEnds]^2,
        upperAtDesignLimit = points[runEnds] == right)
    # Verify the reported boundaries through the ordinary candidate/scale
    # conversion code, including the endpoints limited by design feasibility.
    boundaries <- unique(c(intervals$lower, intervals$upper))
    verifiedResiduals <- vapply(log(boundaries), .getSampleSizePowerResidual, numeric(1L),
        designPlan = designPlan, scenario = scenario, target = target)
    interior <- boundaries > 1 & boundaries < right^2
    if (any(verifiedResiduals < -1e-9 | (interior & abs(verifiedResiduals) > 1e-9))) {
        .stopMultistageResolution(curve, 1, right)
    }
    return(intervals)
}
