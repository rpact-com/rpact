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

#' @include f_design_plan_multistage_futility.R
NULL

.getMeansTDirectedEffects <- function(plan) {
    design <- plan$.design
    bounds <- design$futilityBounds[is.na(design$futilityStops) | design$futilityStops]
    if (design$futilityBoundsScale == "treatmentEffect") {
        bounds <- bounds - plan$thetaH0
        if (!.getDirectionUpper(plan)) {
            bounds <- -bounds
        }
    }
    return(bounds)
}

.getMeansTBoundsAtSize <- function(n, plan) {
    .setSampleSizeFutilityInformation(plan, n)
    return(as.numeric(.getDirectedPlanFutilityBounds(plan)))
}

.getMeansTSampleSizeLimit <- function(plan, scenario, minimum, target) {
    caps <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE, utils::head(.getCriticalValues(plan$.design), -1L) - 0.01)
    left <- minimum
    bounds <- .getMeansTBoundsAtSize(left, plan)
    if (any(bounds > caps)) {
        limit <- list(stage = which.max(bounds - caps), maximum = minimum)
        .stopUnreachableSampleSizePower(plan, scenario, limit, target, NA_real_)
    }
    # For a positive directed effect, both its standardized value and its
    # Student CDF at positive arguments increase with cumulative sample size.
    right <- left * 2
    repeat {
        if (!is.finite(right)) {
            .stopMultistageResolution(scenario, sqrt(left), sqrt(right))
        }
        bounds <- .getMeansTBoundsAtSize(right, plan)
        if (any(bounds > caps)) {
            break
        }
        left <- right
        right <- 2 * right
    }
    while (right - left > 8 * .Machine$double.eps * right) {
        mid <- left + (right - left) / 2
        bounds <- .getMeansTBoundsAtSize(mid, plan)
        if (any(bounds > caps)) {
            right <- mid
        } else {
            left <- mid
        }
    }
    return(list(maximum = max(minimum, left * (1 - 16 * .Machine$double.eps)),
        stage = which.max(bounds - caps)))
}

.getMeansTSearchPoints <- function(n, curve) {
    plan <- curve$plan
    plan$maxNumberOfSubjects <- n
    plan$numberOfSubjects <- outer(curve$rates, n)
    if (is.null(curve$waldReference)) {
        # getFutilityBounds converts all sample sizes in one stage-by-scenario matrix.
        bounds <- .getDirectedPlanFutilityBounds(plan)
    } else {
        # With fixed allocation the Wald boundary scales exactly with sqrt(N).
        reference <- curve$waldReference
        bounds <- outer(reference$bounds, sqrt(n / reference$n))
        bounds[reference$bounds == C_FUTILITY_BOUNDS_DEFAULT, ] <- C_FUTILITY_BOUNDS_DEFAULT
    }
    shift <- outer(sqrt(curve$rates), .getMeansPowerDrift(plan) * sqrt(n))
    if (any(!is.finite(c(bounds, shift)))) {
        .stopMultistageResolution(curve$scenario, sqrt(min(n)), sqrt(max(n)))
    }
    points <- vector("list", length(n))
    for (i in seq_along(n)) {
        points[[i]] <- list(n = n[i], bounds = bounds[, i], shift = shift[, i])
    }
    return(points)
}

.getMeansTPowerEnvelope <- function(bounds, shift, upper, curve) {
    lower <- bounds - utils::head(shift, -1L)
    lower[bounds <= C_FUTILITY_BOUNDS_DEFAULT] <- C_FUTILITY_BOUNDS_DEFAULT
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(lower, C_FUTILITY_BOUNDS_DEFAULT), upper), curve$rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[curve$efficacy]))
}

# With fixed allocation the Welch variance weights are constant. Increasing N
# increases each group size and hence the Welch (or pooled) degrees of freedom.
# The noncentrality for a favorable alternative also increases.
# Thus the fixed-test power and the total adjusted Z shift increase with N.
# Bound the centered continuation thresholds with opposite ends of the interval.
# An ignored efficacy crossing removes a path, reversing its upper threshold ordering.
.classifyMeansTPowerInterval <- function(left, right, curve) {
    if (any(right$shift < left$shift - 1e-12)) {
        .stopMultistageResolution(curve$scenario, sqrt(left$n), sqrt(right$n))
    }
    upperLeft <- curve$critical - left$shift
    upperRight <- curve$critical - right$shift
    highUpper <- ifelse(curve$efficacy, upperRight, upperLeft)
    lowUpper <- ifelse(curve$efficacy, upperLeft, upperRight)
    high <- .getMeansTPowerEnvelope(left$bounds, right$shift, highUpper, curve)
    low <- 0
    if (all(right$bounds - utils::head(left$shift, -1L) < utils::head(lowUpper, -1L))) {
        low <- .getMeansTPowerEnvelope(right$bounds, left$shift, lowUpper, curve)
    }
    if (!is.finite(high) || !is.finite(low) || low > high + 1e-12) {
        .stopMultistageResolution(curve$scenario, sqrt(left$n), sqrt(right$n))
    }
    if (high < curve$target - 1e-14) {
        return(-1L)
    } else if (low > curve$target + 1e-14) {
        return(1L)
    } else if (right$n - left$n <= 1e-10 * right$n) {
        return(0L)
    }
    return(NA_integer_)
}

.getMeansTPointResidual <- function(point, curve) {
    return(.getMeansTPowerEnvelope(point$bounds, point$shift, curve$critical - point$shift, curve) - curve$target)
}

# Stop refining a connected set of undecided cells once it is a single
# crossing bracket at the requested size resolution. Refining each cell
# to machine precision needlessly amplifies noise in the noncentral t CDF.
.bracketMeansTCrossings <- function(status, lower, upper, left, right, curve) {
    undecided <- which(is.na(status))
    if (length(undecided) == 0L) {
        return(status)
    }
    cells <- undecided[order(lower[undecided])]
    groups <- cumsum(c(TRUE, lower[cells[-1L]] != upper[utils::head(cells, -1L)]))
    for (indices in split(cells, groups)) {
        first <- indices[1L]
        last <- utils::tail(indices, 1L)
        if (upper[last] - lower[first] > 1e-7 * upper[last]) {
            next
        }
        points <- c(left[indices], right[last])
        signs <- sign(vapply(points, .getMeansTPointResidual, numeric(1L), curve = curve))
        if (all(is.finite(signs)) && signs[1L] * utils::tail(signs, 1L) < 0 &&
                length(rle(signs[signs != 0])$values) == 2L) {
            status[indices] <- 0L
        }
    }
    return(status)
}

.partitionMeansTPower <- function(minimum, maximum, curve) {
    endpoints <- .getMeansTSearchPoints(c(minimum, maximum), curve)
    left <- endpoints[1L]
    right <- endpoints[2L]
    pieces <- list()
    # More analyses can produce shallow crossings requiring more subdivisions.
    remaining <- max(8192L, 4096L * length(curve$rates))
    repeat {
        lower <- vapply(left, "[[", numeric(1L), "n")
        upper <- vapply(right, "[[", numeric(1L), "n")
        remaining <- remaining - length(left)
        if (remaining < 0L) {
            .stopMultistageResolution(curve$scenario, sqrt(min(lower)), sqrt(max(upper)))
        }
        status <- vapply(seq_along(left), function(i) {
            return(.classifyMeansTPowerInterval(left[[i]], right[[i]], curve))
        }, integer(1L))
        status <- .bracketMeansTCrossings(status, lower, upper, left, right, curve)
        split <- is.na(status)
        pieces[[length(pieces) + 1L]] <- data.frame(left = lower[!split],
            right = upper[!split], status = status[!split])
        if (!any(split)) {
            break
        }
        mid <- .getMeansTSearchPoints(sqrt(lower[split]) * sqrt(upper[split]), curve)
        left <- c(left[split], mid)
        right <- c(mid, right[split])
    }
    result <- do.call(rbind, pieces)
    return(result[order(result$left), , drop = FALSE])
}

.getMeansTIntervalPlan <- function(plan, scenario, minimum, target) {
    limit <- .getMeansTSampleSizeLimit(plan, scenario, minimum, target)
    design <- plan$.design
    curve <- list(plan = plan, scenario = scenario, rates = design$informationRates, target = target,
        critical = .getCriticalValues(design),
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(design, rep(1, design$kMax)) == 1)
    if (design$futilityBoundsScale == "effectEstimate") {
        curve$waldReference <- list(n = minimum, bounds = .getMeansTBoundsAtSize(minimum, plan))
    }
    pieces <- .partitionMeansTPower(minimum, limit$maximum, curve)
    runs <- rle(pieces$status)
    if (any(utils::head(runs$values, -1L) * utils::tail(runs$values, -1L) < 0)) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(limit$maximum))
    }
    ends <- cumsum(runs$lengths)
    starts <- ends - runs$lengths + 1L
    enter <- numeric()
    leave <- numeric()
    if (runs$values[1L] == 1L) {
        enter <- minimum
    }
    for (i in which(runs$values == 0L)) {
        lo <- pieces$left[starts[i]]
        hi <- pieces$right[ends[i]]
        values <- vapply(log(c(lo, hi)), .getSampleSizePowerResidual, numeric(1L),
            plan = plan, scenario = scenario, target = target)
        if (hi - lo > 1e-7 * hi || !all(is.finite(values)) || all(values == 0) || values[1L] * values[2L] > 0) {
            .stopMultistageResolution(scenario, sqrt(lo), sqrt(hi))
        }
        crossing <- .getOneDimensionalRoot(.getSampleSizePowerResidual, plan = plan, scenario = scenario,
            target = target, lower = log(lo), upper = log(hi), tolerance = 1e-13,
            callingFunctionInformation = scenario$functionName)
        if (!is.finite(crossing)) {
            .stopMultistageResolution(scenario, sqrt(lo), sqrt(hi))
        }
        n <- max(lo, min(hi, exp(crossing)))
        if (values[2L] > values[1L]) {
            enter <- c(enter, n)
        } else {
            if (i == 1L) {
                enter <- minimum
            }
            leave <- c(leave, n)
        }
    }
    if (length(enter) == 0L) {
        .stopUnreachableSampleSizePower(plan, scenario, limit, target, NA_real_)
    }
    if (length(leave) < length(enter)) {
        leave <- c(leave, limit$maximum)
    }
    if (length(enter) != length(leave) || any(enter > leave) ||
            any(utils::head(leave, -1L) >= utils::tail(enter, -1L))) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(limit$maximum))
    }
    intervals <- data.frame(lower = enter, upper = leave, upperAtDesignLimit = leave == limit$maximum)
    endpoints <- unique(c(enter, leave))
    residual <- vapply(log(endpoints), .getSampleSizePowerResidual, numeric(1L),
        plan = plan, scenario = scenario, target = target)
    interior <- endpoints > minimum & endpoints < limit$maximum
    if (any(!is.finite(residual) | residual < -1e-9 | (interior & abs(residual) > 1e-9))) {
        .stopMultistageResolution(scenario, sqrt(minimum), sqrt(limit$maximum))
    }
    return(.getVerifiedSampleSizeFutilityResult(plan, scenario, enter[1L], intervals, limit, target, minimum))
}
