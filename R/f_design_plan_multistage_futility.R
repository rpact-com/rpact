## |
## |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
## |  This file is part of the rpact R package.
## |
## |  RPACT — Statistical Tools for Drug Development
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

# x = sqrt(total sample size). Use the same one-sided probability recursion,
# clipping and efficacy mask as PowerAndAverageSampleNumberResult. unitBounds
# comes from getFutilityBounds() at unit information size in this scenario.
.getMultistageResidual <- function(x, curve) {
    lower <- (curve$unitBounds - utils::head(curve$drift, -1L)) * x
    lower[curve$disabled] <- C_FUTILITY_BOUNDS_DEFAULT
    upper <- curve$critical - curve$drift * x
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(lower, C_FUTILITY_BOUNDS_DEFAULT), upper), curve$rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[curve$efficacy]) - curve$target)
}

.stopMultistageResolution <- function(curve, left, right) {
    stopRuntimeIssue("Could not resolve all target-power intervals for alternative ", curve$alternative, ".",
        functionName = curve$functionName, parameter = curve$parameter, value = curve$alternative,
        constraint = "all target-power intervals numerically resolved",
        context = list(targetPower = curve$target, minimumN = left^2, maximumN = right^2),
        diagnosticId = "futility.sample_size_interval_resolution")
}

# On each smooth piece the quadrature nodes and panel widths are affine in x.
# Bound the analytic extension of the *implemented quadrature* on a disk
# about any real point of that piece. For a standard normal PDF or CDF with
# imaginary argument y, its modulus is bounded by exp(y^2/2) times the real
# PDF bound or 1, respectively (integrate along a horizontal line for the CDF).
.getMultistageTaylorBound <- function(curve) {
    k <- length(curve$rates)
    lowerSlope <- c(abs(curve$unitBounds - utils::head(curve$drift, -1L)), 0)
    lowerSlope[c(curve$disabled, TRUE)] <- 0
    speed <- pmax(lowerSlope, abs(curve$drift))
    rho <- sqrt(c(0, utils::head(curve$rates, -1L)) / curve$rates)
    sd <- sqrt(c(curve$rates[1L], diff(curve$rates)) / curve$rates)
    argumentSpeed <- (speed + rho * c(0, utils::head(speed, -1L))) / sd
    radius <- 1 / max(argumentSpeed)
    # All Newton-Cotes weights are positive and sum to the panel width.
    # At a real center the clipped width is at most 14. On the disk it
    # increases by at most radius times the sum of the two edge speeds.
    width <- C_UPPER_BOUNDS_DEFAULT - C_FUTILITY_BOUNDS_DEFAULT + 2 * radius * speed
    densityMass <- cumprod(utils::head(width * exp(0.5) / (sqrt(2 * pi) * sd), -1L))
    # Each rejection term is a difference of at most three CDF integrals.
    modulus <- 1 + 3 * exp(0.5) * sum(c(1, densityMass) + c(1, 1, utils::head(densityMass, -1L)))
    return(list(radius = radius, modulus = modulus))
}

# Interpolate at nine Chebyshev nodes on [-1, 1]. Bound the interpolation
# error using the Taylor tail on the enclosing disk (Cauchy's estimate).
# Multiplication by abs(inverse Vandermonde) also bounds the errors of the
# polynomial coefficients, hence of its first two derivatives on [-1, 1].
.getMultistagePowerKnots <- function(left, right, curve, depth = 0L) {
    curve$budget$remaining <- curve$budget$remaining - 1L
    if (curve$budget$remaining < 0L) {
        .stopMultistageResolution(curve, left, right)
    }
    half <- (right - left) / 2
    mid <- left + half
    ratio <- half / curve$radius
    if (ratio < 0.5) {
        values <- vapply(mid + half * curve$nodes, .getMultistageResidual, numeric(1L), curve = curve)
        coefficients <- as.vector(curve$inverse %*% values)
        degrees <- seq_along(coefficients) - 1L
        n <- length(degrees)
        tail <- curve$modulus * ratio^n / (1 - ratio)
        # Allow for double-precision evaluation of the probability recursion.
        errors <- curve$rowNorms * (tail + 64 * .Machine$double.eps)
        magnitude <- abs(coefficients) + errors
        if (abs(coefficients[1L]) > sum(magnitude[-1L]) + errors[1L] + tail + 1e-10) {
            return(numeric())
        }
        # For ratio < 1/2, the geometric Taylor tail has mean excess
        # degree <= 1 and second factorial moment <= 2.
        derivativeError <- sum(degrees * errors) + (n + 1) * tail
        if (abs(coefficients[2L]) > sum((degrees * magnitude)[-(1:2)]) + derivativeError) {
            return(numeric())
        }
        second <- degrees * (degrees - 1L)
        curvatureError <- sum(second * errors) + (n * (n + 1) + 2) * tail
        if (2 * abs(coefficients[3L]) > sum((second * magnitude)[-(1:3)]) + curvatureError) {
            # Strict curvature permits at most one extremum. Include it even
            # when the target is touched without a sign change.
            derivative <- (degrees * coefficients)[-1L]
            atLeft <- sum(derivative * (-1)^(degrees[-1L] - 1L))
            atRight <- sum(derivative)
            if (min(atLeft, atRight) > derivativeError || max(atLeft, atRight) < -derivativeError) {
                return(numeric())
            }
            optimum <- stats::optimize(.getMultistageResidual, c(left, right), curve = curve,
                maximum = coefficients[3L] < 0, tol = 1e-13)
            point <- unname(optimum[[1L]])
            if (atLeft * atRight < 0 && min(abs(atLeft), abs(atRight)) > derivativeError) {
                return(c(extremum = point))
            }
            # At an ambiguous endpoint, accept an interior extremum only
            # when its observed value improves on both ends beyond roundoff.
            ends <- values[c(1L, n)]
            improvement <- if (coefficients[3L] < 0) {
                optimum$objective - max(ends)
            } else {
                min(ends) - optimum$objective
            }
            if (improvement > 128 * .Machine$double.eps) {
                return(c(extremum = point))
            }
            if (abs(optimum$objective) <= 1e-10) {
                .stopMultistageResolution(curve, left, right)
            }
            return(point)
        }
    }
    if (!is.finite(mid) || mid <= left || mid >= right || depth >= 45L) {
        .stopMultistageResolution(curve, left, right)
    }
    return(c(.getMultistagePowerKnots(left, mid, curve, depth + 1L), mid,
        .getMultistagePowerKnots(mid, right, curve, depth + 1L)))
}

.getMultistageBreaks <- function(curve, left, right) {
    clip <- c(C_FUTILITY_BOUNDS_DEFAULT, C_UPPER_BOUNDS_DEFAULT)
    interimDrift <- utils::head(curve$drift, -1L)
    breaks <- C_FUTILITY_BOUNDS_DEFAULT / curve$unitBounds
    for (boundary in clip) {
        breaks <- c(breaks, (curve$critical - boundary) / curve$drift,
            boundary / (curve$unitBounds - interimDrift))
    }
    return(sort(unique(c(left, breaks[is.finite(breaks) & breaks > left & breaks < right], right))))
}

.getMultistageTargetIntervals <- function(plan, scenario, unitBounds, limit, target) {
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(plan, scenario, limit, target, NA_real_)
    }
    rates <- plan$.design$informationRates
    nodes <- cos(pi * (0:8) / 8)
    inverse <- solve(outer(nodes, 0:8, "^"))
    curve <- c(scenario, list(rates = rates, unitBounds = unitBounds, target = target,
        critical = .getCriticalValues(plan$.design), drift = scenario$slope * sqrt(rates),
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(plan$.design, rep(1, length(rates))) == 1,
        nodes = nodes, inverse = inverse, rowNorms = rowSums(abs(inverse))))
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
    for (i in seq_len(max(1L, length(breaks) - 1L))) {
        left <- breaks[i]
        end <- breaks[min(i + 1L, length(breaks))]
        curve$disabled <- unitBounds * ((left + end) / 2) <= C_FUTILITY_BOUNDS_DEFAULT
        bound <- .getMultistageTaylorBound(curve)
        curve$radius <- bound$radius
        curve$modulus <- bound$modulus
        inner <- numeric()
        if (end > left) {
            inner <- .getMultistagePowerKnots(left, end, curve)
        }
        contacts <- inner[names(inner) == "extremum"]
        knots <- sort(unique(c(left, unname(inner), end)))
        values <- vapply(knots, .getMultistageResidual, numeric(1L), curve = curve)
        values[knots %in% c(contacts, 1, right) & abs(values) <= 1e-10] <- 0
        if (!is.null(previousEnd) && (previousEnd >= 0) != (values[1L] >= 0)) {
            # The numeric disabled-bound convention can cause a jump at -6.
            # An open endpoint cannot be represented by targetPowerIntervals.
            .stopMultistageResolution(curve, left, left)
        }
        change <- which(utils::head(values, -1L) * utils::tail(values, -1L) < 0)
        roots <- numeric(length(change))
        for (j in seq_along(change)) {
            index <- change[j]
            roots[j] <- .getOneDimensionalRoot(.getMultistageResidual, curve = curve,
                lower = knots[index], upper = knots[index + 1L], tolerance = 1e-12,
                callingFunctionInformation = scenario$functionName)
            if (!is.finite(roots[j])) {
                .stopMultistageResolution(curve, knots[index], knots[index + 1L])
            }
        }
        points <- c(points, knots, roots)
        residual <- c(residual, values, rep(0, length(roots)))
        previousEnd <- utils::tail(values, 1L)
    }
    indices <- order(points)
    points <- points[indices]
    runs <- rle(residual[indices] >= 0)
    ends <- cumsum(runs$lengths)[runs$values]
    if (length(ends) == 0L) {
        .stopUnreachableSampleSizePower(plan, scenario, limit, target, NA_real_)
    }
    starts <- ends - runs$lengths[runs$values] + 1L
    intervals <- data.frame(lower = points[starts]^2, upper = points[ends]^2,
        upperAtDesignLimit = points[ends] == right)
    # Verify the reported boundaries through the ordinary candidate/scale
    # conversion code, including the endpoints limited by design feasibility.
    boundaries <- unique(c(intervals$lower, intervals$upper))
    check <- vapply(log(boundaries), .getSampleSizePowerResidual, numeric(1L),
        plan = plan, scenario = scenario, target = target)
    interior <- boundaries > 1 & boundaries < right^2
    if (any(check < -1e-9 | (interior & abs(check) > 1e-9))) {
        .stopMultistageResolution(curve, 1, right)
    }
    return(intervals)
}
