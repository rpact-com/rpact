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

# Evaluate the same marginal information, conversion and rejection probability as the power plan.
.getCountDurationState <- function(followUp, plan, recruitment) {
    plan$followUpTime <- followUp
    information <- .getFisherInformationCountDataAtAnalysisTime(plan$lambda1, plan$lambda2,
        plan$overdispersion, NA_real_, plan$accrualTime + followUp, recruitment$recruit1, recruitment$recruit2)
    plan$maxInformation <- information
    bounds <- if (information == 0) {
        rep(0, plan$.design$kMax - 1L)
    } else {
        as.numeric(.getDirectedPlanFutilityBounds(plan))
    }
    return(list(time = followUp, information = information, bounds = bounds))
}

.getCountDurationPower <- function(bounds, information, search) {
    if (any(bounds > search$limit)) {
        return(-Inf)
    }
    .setPowerFutilityScenario(search$plan$.design, bounds)
    result <- getPowerAndAverageSampleNumber(search$plan$.design,
        theta = search$effect * sqrt(information / search$n), nMax = search$n)
    return(result$overallReject)
}

# Use a common centered normal path across durations. At an enabled efficacy look,
# lowering the upper boundary can only add rejections. At a disabled look only
# continuation counts, so use the higher upper boundary instead.
.getCountDurationPowerUpperBound <- function(left, right, search) {
    bounds <- pmin(left$bounds, right$bounds)
    if (any(bounds > search$limit)) {
        return(-Inf)
    }
    drift <- search$effect * sqrt(right$information * search$rates)
    upper <- search$critical - drift
    disabled <- !search$efficacy
    upper[disabled] <- search$critical[disabled] -
        search$effect * sqrt(left$information * search$rates[disabled])
    lower <- bounds - utils::head(drift, -1L)
    # At -6 the power kernel switches to a fixed centered sentinel.
    alwaysDisabled <- pmax(left$bounds, right$bounds) <= C_FUTILITY_BOUNDS_DEFAULT
    lower[alwaysDisabled] <- C_FUTILITY_BOUNDS_DEFAULT
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(lower, C_FUTILITY_BOUNDS_DEFAULT), upper), search$rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[search$efficacy]))
}

.findFirstCountDuration <- function(left, right, search) {
    if (.getCountDurationPowerUpperBound(left, right, search) < search$target) {
        return(NULL)
    }
    mid <- left$time + (right$time - left$time) / 2
    if (right$time - left$time <= 1e-8 * max(1, right$time) &&
            .getCountDurationPower(right$bounds, right$information, search) >= search$target) {
        return(right)
    }
    if (mid <= left$time || mid >= right$time) {
        return(NULL)
    }
    middle <- .getCountDurationState(mid, search$plan, search$recruitment)
    found <- .findFirstCountDuration(left, middle, search)
    if (!is.null(found)) {
        return(found)
    }
    return(.findFirstCountDuration(middle, right, search))
}

.getCountDurationScenario <- function(plan, lambda1, lambda2, ratio) {
    plan$lambda2 <- lambda2
    plan$lambda1 <- lambda1
    plan$theta <- lambda1 / plan$lambda2
    plan$allocationRatioPlanned <- ratio
    .assertIsInOpenInterval(ratio, "allocationRatioPlanned", lower = 0, upper = Inf)
    if (plan$accrualIntensity <= 0 || ceiling(plan$accrualTime * plan$accrualIntensity) < 2) {
        stopConflictingArguments("The recruitment schedule must enroll subjects in both groups.",
            functionName = "getSampleSizeCounts", parameter = "accrualIntensity", value = plan$accrualIntensity,
            relatedParameter = "accrualTime", relatedValue = plan$accrualTime,
            constraint = "at least two recruited subjects", diagnosticId = "counts.duration_recruitment")
    }
    recruitment <- .getCountDataRecruitmentTimes(plan, ratio, NA_real_)
    n1 <- length(recruitment$recruit1)
    n2 <- length(recruitment$recruit2)
    plan$maxNumberOfSubjects <- n1 + n2
    sign <- ifelse(.getDirectionUpper(plan), 1, -1)
    effect <- sign * log(plan$theta / plan$thetaH0)
    if (!is.finite(effect) || effect <= 0) {
        stopConflictingArguments("The alternative rate must lie in the rejection direction.",
            functionName = "getSampleSizeCounts", parameter = "lambda1", value = lambda1,
            relatedParameter = "thetaH0", relatedValue = plan$thetaH0,
            constraint = "positive finite directed log rate ratio", diagnosticId = "futility.counts_block_direction")
    }
    stages <- seq_len(plan$.design$kMax - 1L)
    target <- 1 - plan$getBeta()
    critical <- .getCriticalValues(plan$.design)
    search <- list(plan = plan, recruitment = recruitment, target = target, effect = effect, n = n1 + n2,
        critical = critical, rates = plan$.design$informationRates,
        efficacy = .getNoEarlyEfficacyZeroCorrectedValues(plan$.design, rep(TRUE, length(critical))) == 1,
        limit = pmin(C_FUTILITY_BOUNDS_MAX_VALUE, critical[stages] - 0.01))
    left <- .getCountDurationState(0, plan, recruitment)
    selected <- NULL
    if (.getCountDurationPower(left$bounds, left$information, search) >= target) {
        selected <- left
    }
    if (plan$overdispersion > 0) {
        # Each subject contributes at most 1 / dispersion, at every positive rate.
        cap <- 1 / (plan$overdispersion * (1 / n1 + 1 / n2))
        delta <- plan$.design$futilityBounds
        if (plan$.design$futilityBoundsScale == "treatmentEffect") {
            delta <- sign * log(delta / plan$thetaH0)
        }
        limitingBounds <- delta * sqrt(cap * plan$.design$informationRates[stages])
        limitingBounds[which(!plan$.design$futilityStops)] <- C_FUTILITY_BOUNDS_DEFAULT
        asymptote <- list(information = cap, bounds = limitingBounds)
    }
    step <- max(1, plan$accrualTime)
    while (is.null(selected)) {
        if (any(left$bounds > search$limit) || (plan$overdispersion > 0 &&
                .getCountDurationPowerUpperBound(left, asymptote, search) <= target)) {
            stopConflictingArguments("No admissible study duration attains target power ", target,
                " for lambda1 = ", lambda1, " with the specified recruitment and futility bounds.",
                functionName = "getSampleSizeCounts", parameter = "futilityBounds", value = plan$.design$futilityBounds,
                relatedParameter = "lambda1", relatedValue = lambda1, constraint = "target attainable after accrual ends",
                context = list(targetPower = target, accrualTime = plan$accrualTime, accrualIntensity = plan$accrualIntensity),
                diagnosticId = "counts.duration_target_unattainable")
        }
        right <- .getCountDurationState(left$time + step, plan, recruitment)
        if (!is.finite(right$information) || right$information <= left$information) {
            stopRuntimeIssue("Further follow-up cannot resolve the target power for lambda1 = ", lambda1, ".",
                functionName = "getSampleSizeCounts", constraint = "numerically distinguishable follow-up information",
                context = list(lambda1 = lambda1, followUpTime = right$time, targetPower = target),
                diagnosticId = "counts.duration_resolution")
        }
        selected <- .findFirstCountDuration(left, right, search)
        left <- right
        step <- 2 * step
    }
    plan$followUpTime <- selected$time
    information <- selected$information
    n <- n1 + n2
    power <- .getCountSampleSizePower(plan, n, effect * sqrt(information / n), information / n, c(0, 0.5, 1))
    calendar <- vapply(plan$.design$informationRates[stages], .getCalendarTime, numeric(1L),
        n1 = n1, n2 = n2, shift = information * effect^2, accrualTime = plan$accrualTime,
        recruit1 = recruitment$recruit1, recruit2 = recruitment$recruit2, fixedExposureTime = NA_real_,
        lambda1 = lambda1, lambda2 = plan$lambda2, thetaH0 = plan$thetaH0, overdispersion = plan$overdispersion)
    return(list(n1 = n1, n2 = n2, followUp = selected$time, recruitment = recruitment,
        calendarTime = c(calendar, plan$accrualTime + selected$time), information = information,
        expectedInformation = power$averageSampleNumber * (information / n),
        reject = as.numeric(power$rejectPerStage[, 3L]), futility = as.numeric(power$futilityPerStage[, 3L]),
        bounds = as.numeric(plan$futilityBoundsZValueScale), achievedPower = power$overallReject[3L]))
}
