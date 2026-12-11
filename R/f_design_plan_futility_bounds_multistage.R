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

# x = sqrt(total sample size). Use the same one-sided probability recursion,
# clipping and efficacy mask as PowerAndAverageSampleNumberResult. unitBounds
# comes from getFutilityBounds() at unit information size in this scenario.
.getMultistageResidual <- function(x, curve) {
    lower <- utils::head(curve$lowerIntercept + curve$lowerSlope * x, -1L)
    lower[curve$disabled] <- C_FUTILITY_BOUNDS_DEFAULT
    upper <- curve$upperIntercept - curve$drift * x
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

# On a piece between clipping points, every quadrature node is affine in
# sqrt(N). Determine the actual width and signed edge slopes of each panel.
.getMultistageLocalPanels <- function(mid, curve) {
    lowerSlope <- curve$lowerSlope
    lowerSlope[c(curve$disabled, TRUE)] <- 0
    lower <- curve$lowerIntercept + lowerSlope * mid
    lower[c(curve$disabled, TRUE)] <- C_FUTILITY_BOUNDS_DEFAULT
    upper <- curve$upperIntercept - curve$drift * mid
    upperSlope <- -curve$drift
    lowerClip <- C_FUTILITY_BOUNDS_DEFAULT
    upperClip <- C_UPPER_BOUNDS_DEFAULT
    # The first marginal CDF is only clipped from above, before grid clipping.
    firstSpeed <- max(abs(c(lowerSlope[1L], upperSlope[1L])))
    lowerSlope[lower <= lowerClip | lower >= upperClip] <- 0
    upperSlope[upper <= lowerClip | upper >= upperClip] <- 0
    width <- pmin(upperClip, pmax(lowerClip, upper)) - pmin(upperClip, pmax(lowerClip, lower))
    slow <- pmin(lowerSlope, upperSlope)
    fast <- pmax(lowerSlope, upperSlope)
    # Conditional Gaussian arguments use differences of consecutive nodes.
    # Common translation of the two panels therefore cancels in part.
    speed <- pmax(abs(fast - curve$rho * c(0, utils::head(slow, -1L))),
        abs(slow - curve$rho * c(0, utils::head(fast, -1L)))) / curve$sd
    speed[1L] <- max(speed[1L], firstSpeed)
    return(list(width = width, widthSlope = upperSlope - lowerSlope, speed = speed))
}

# On the Bernstein ellipse with imaginary semiaxis height, |phi| and |Phi|
# grow by at most exp((height * speed)^2 / 2) relative to their real bounds.
# Positive Newton-Cotes weights sum to the local (complex) panel width.
.getMultistageInterpolationError <- function(mid, half, curve) {
    panels <- .getMultistageLocalPanels(mid, curve)
    n <- length(curve$nodes)
    fastest <- max(panels$speed)
    if (fastest == 0) {
        return(c(0, 0, 0))
    }
    height <- sqrt(n / sum((panels$speed / fastest)^2)) / fastest
    if (!is.finite(height)) {
        return(rep(Inf, 3L))
    }
    aspect <- height / half
    if (aspect < 1) {
        return(rep(Inf, 3L))
    }
    major <- sqrt(height^2 + half^2)
    width <- panels$width + major * abs(panels$widthSlope)
    growth <- exp((height * panels$speed)^2 / 2)
    mass <- c(1, cumprod(utils::head(width * growth / (sqrt(2 * pi) * curve$sd), -1L)))
    cdf <- mass * growth
    modulus <- 1 + sum(cdf + c(1, 2 * utils::head(cdf, -1L)))

    # Chebyshev coefficients satisfy |a_j| <= 2 M / ellipse^j. At the
    # Lobatto nodes, omitted modes alias to lower modes. Bound both terms
    # using ||T_j|| <= 1, ||T'_j|| <= j^2 and ||T''_j|| <= j^4.
    ellipse <- aspect + sqrt(1 + aspect^2)
    powers <- c(0, 2, 4)
    return(4 * modulus * ellipse^(-n) * n^powers / (1 - (1 + 1 / n)^powers / ellipse))
}

.getMultistagePowerKnots <- function(left, right, curve, depth = 0L) {
    curve$budget$remaining <- curve$budget$remaining - 1L
    if (curve$budget$remaining < 0L) {
        .stopMultistageResolution(curve, left, right)
    }
    half <- (right - left) / 2
    mid <- left + half
    error <- .getMultistageInterpolationError(mid, half, curve)
    if (all(is.finite(error))) {
        values <- vapply(mid + half * curve$nodes, .getMultistageResidual, numeric(1L), curve = curve)
        coefficients <- as.vector(curve$transform %*% values)
        # Each DCT coefficient is a weighted sum with absolute weights <= 2.
        roundoff <- 128 * .Machine$double.eps
        magnitude <- abs(coefficients) + roundoff
        if (abs(coefficients[1L]) > sum(magnitude[-1L]) + roundoff + error[1L] + 1e-10) {
            return(numeric())
        }
        first <- curve$degrees^2
        derivativeError <- sum(first) * roundoff + error[2L]
        if (abs(coefficients[2L]) > sum((first * abs(coefficients))[-(1:2)]) + derivativeError) {
            return(numeric())
        }
        second <- first * (first - 1) / 3
        curvatureError <- sum(second) * roundoff + error[3L]
        if (4 * abs(coefficients[3L]) > sum((second * abs(coefficients))[-(1:3)]) + curvatureError) {
            # Strict curvature permits at most one extremum.
            derivative <- (first * coefficients)[-1L]
            atLeft <- sum(derivative * (-1)^(curve$degrees[-1L] - 1L))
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
            ends <- values[c(1L, length(values))]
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
    breaks <- C_FUTILITY_BOUNDS_DEFAULT / curve$unitBounds
    for (boundary in clip) {
        breaks <- c(breaks, (curve$upperIntercept - boundary) / curve$drift,
            utils::head((boundary - curve$lowerIntercept) / curve$lowerSlope, -1L))
    }
    return(sort(unique(c(left, breaks[is.finite(breaks) & breaks > left & breaks < right], right))))
}

.getMultistageTargetIntervals <- function(designPlan, scenario, unitBounds, limit, target) {
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    rates <- designPlan$.design$informationRates
    degrees <- 0:16
    angles <- pi * degrees / max(degrees)
    nodes <- cos(angles)
    transform <- 2 * cos(outer(degrees, angles)) / max(degrees)
    ends <- c(1L, length(nodes))
    transform[ends, ] <- transform[ends, ] / 2
    transform[, ends] <- transform[, ends] / 2
    # In centered Z coordinates the rate variance correction shifts each
    # active boundary by a stage-specific constant. The disabled-bound test
    # and the admissible design limit still use the uncentered unit bounds.
    drift <- scenario$slope * sqrt(rates)
    offset <- scenario$correction * sqrt(rates)
    curve <- c(scenario, list(rates = rates, unitBounds = unitBounds, target = target,
        upperIntercept = .getCriticalValues(designPlan$.design) - offset, drift = drift,
        lowerIntercept = -offset, lowerSlope = c(unitBounds, 0) - drift,
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, rep(1, length(rates))) == 1,
        nodes = nodes, degrees = degrees, transform = transform,
        rho = sqrt(c(0, utils::head(rates, -1L)) / rates),
        sd = sqrt(c(rates[1L], diff(rates)) / rates)))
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
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    starts <- ends - runs$lengths[runs$values] + 1L
    intervals <- data.frame(lower = points[starts]^2, upper = points[ends]^2,
        upperAtDesignLimit = points[ends] == right)
    # Verify the reported boundaries through the ordinary candidate/scale
    # conversion code, including the endpoints limited by design feasibility.
    boundaries <- unique(c(intervals$lower, intervals$upper))
    check <- vapply(log(boundaries), .getSampleSizePowerResidual, numeric(1L),
        designPlan = designPlan, scenario = scenario, target = target)
    interior <- boundaries > 1 & boundaries < right^2
    if (any(check < -1e-9 | (interior & abs(check) > 1e-9))) {
        .stopMultistageResolution(curve, 1, right)
    }
    return(intervals)
}
