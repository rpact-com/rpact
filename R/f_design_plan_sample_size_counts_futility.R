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

.getCountAllocationBlock <- function(ratio) {
    # Continued-fraction convergents give the reduced integer allocation. Accept
    # a block only when its quotient reproduces the supplied R value exactly.
    previous <- c(0, 1)
    current <- c(1, 0)
    remainder <- ratio
    while (is.finite(remainder) && ratio > 0) {
        whole <- floor(remainder)
        block <- whole * current + previous
        if (sum(block) > .Machine$integer.max) {
            break
        }
        if (block[1L] / block[2L] == ratio) {
            return(block)
        }
        previous <- current
        current <- block
        remainder <- 1 / (remainder - whole)
    }
    stopIllegalArgument("Specify a fixed positive allocation ratio representable by an integer allocation block.",
        functionName = "getSampleSizeCounts", parameter = "allocationRatioPlanned", value = ratio,
        constraint = "positive ratio with a representable whole-subject allocation block",
        diagnosticId = "futility.counts_allocation_block")
}

.getCountSampleSizePower <- function(plan, n, slope, informationPerSubject, fractions = 1) {
    plan$maxNumberOfSubjects <- n
    plan$maxInformation <- n * informationPerSubject
    .resolvePlanFutility(plan, "getSampleSizeCounts")
    result <- getPowerAndAverageSampleNumber(plan$.design, theta = fractions * slope, nMax = n)
    if (any(!is.finite(result$overallReject))) {
        stopRuntimeIssue("Power evaluation failed at total sample size ", n, ".",
            functionName = "getSampleSizeCounts", parameter = "lambda1", value = plan$lambda1,
            constraint = "finite rejection probabilities",
            context = list(maximumN = n, lambda2 = plan$lambda2), diagnosticId = "futility.sample_size_power_evaluation")
    }
    return(result)
}

.getMonotoneCountTargetBlock <- function(plan, blockSize, slope, informationPerSubject, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    lower <- 0
    upper <- min(1, lastBlock)
    while (upper > 0) {
        power <- .getCountSampleSizePower(plan, upper * blockSize, slope, informationPerSubject)
        if (power$overallReject >= target) {
            break
        }
        lower <- upper
        upper <- min(2 * upper, lastBlock)
        if (lower == upper) {
            break
        }
    }
    if (lower == upper) {
        stopConflictingArguments("The target power cannot be reached at an admissible allocation block for lambda1 = ", plan$lambda1, ".",
            functionName = "getSampleSizeCounts", parameter = "lambda1", value = plan$lambda1,
            relatedParameter = "futilityBounds", relatedValue = plan$.design$futilityBounds,
            constraint = "target power attainable before the sample size or continuation limit",
            context = list(targetPower = target, maximumBlocks = lastBlock, blockSize = blockSize),
            diagnosticId = "futility.counts_target_unreachable")
    }
    while (upper - lower > 1) {
        middle <- floor((lower + upper) / 2)
        power <- .getCountSampleSizePower(plan, middle * blockSize, slope, informationPerSubject)
        if (power$overallReject >= target) {
            upper <- middle
        } else {
            lower <- middle
        }
    }
    return(upper)
}

.getFirstCountTargetBlock <- function(plan, intervals, blockSize, scenario, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    for (i in seq_len(nrow(intervals))) {
        # Check the neighbors of the lower root to handle rounding at a whole block.
        first <- max(1, floor(intervals$lower[i] / blockSize))
        last <- min(lastBlock, ceiling(intervals$upper[i] / blockSize), first + 2)
        if (first <= last) {
            for (blocks in seq(first, last)) {
                power <- .getCountSampleSizePower(plan, blocks * blockSize, scenario$slope, scenario$informationPerSubject)
                if (power$overallReject >= target) {
                    return(blocks)
                }
            }
        }
    }
    stopConflictingArguments("No whole allocation block attains the target power for lambda1 = ", plan$lambda1, ".",
        functionName = "getSampleSizeCounts", parameter = "allocationRatioPlanned", value = plan$allocationRatioPlanned,
        relatedParameter = "lambda1", relatedValue = plan$lambda1,
        constraint = "a target interval contains an admissible whole allocation block",
        context = list(targetPower = target, targetIntervals = intervals, blockSize = blockSize),
        diagnosticId = "futility.counts_no_target_block")
}

.getCountScenarioTargetIntervals <- function(result, index, plan, ratio) {
    if (is.null(result$intervals)) {
        # In a mixed plan the monotone scenario also needs its continuous entry
        # point, which may lie between the selected block and its predecessor.
        scenario <- result$curve
        plan$lambda1 <- scenario$alternative
        plan$theta <- plan$lambda1 / plan$lambda2
        plan$allocationRatioPlanned <- ratio
        selected <- result$n1 + result$n2
        lower <- max(1, selected - result$blockSize)
        target <- 1 - plan$getBeta()
        if (.getSampleSizePowerResidual(log(lower), plan, scenario, target) < 0) {
            lower <- exp(.getOneDimensionalRoot(.getSampleSizePowerResidual, plan = plan, scenario = scenario,
                target = target, lower = log(lower), upper = log(selected), tolerance = 1e-12,
                callingFunctionInformation = scenario$functionName))
        }
        result$nMax <- lower
    }
    return(.getScenarioTargetIntervals(result, index, result$curve$alternative))
}

.getCountSampleSizeFutilityScenario <- function(plan, lambda1, ratio) {
    block <- .getCountAllocationBlock(ratio)
    blockSize <- sum(block)
    plan$lambda1 <- lambda1
    plan$theta <- lambda1 / plan$lambda2
    plan$allocationRatioPlanned <- ratio
    variance <- .getVarianceEstimate(lambda1, plan$lambda2, ratio, plan$overdispersion,
        plan$accrualTime, plan$followUpTime, plan$fixedExposureTime, NA_real_, NA_real_)
    directedEffect <- (2 * .getDirectionUpper(plan) - 1) * log(plan$theta / plan$thetaH0)
    slope <- directedEffect / sqrt(variance)
    plan$maxNumberOfSubjects <- 1
    plan$maxInformation <- 1 / variance
    unitBounds <- as.numeric(.getDirectedPlanFutilityBounds(plan))
    drift <- slope * sqrt(head(plan$.design$informationRates, -1L))
    nonmonotone <- any(unitBounds > drift + 8 * .Machine$double.eps * abs(drift))
    if (!is.finite(slope) || slope <= 0 || any(!is.finite(unitBounds)) ||
            (nonmonotone && !plan$.design$kMax %in% 2:10)) {
        stopConflictingArguments("Count sample size planning requires positive directed drift and supports nonmonotone limits for two to ten analyses.",
            functionName = "getSampleSizeCounts", parameter = "futilityBounds", value = plan$.design$futilityBounds,
            relatedParameter = "lambda1", relatedValue = lambda1,
            constraint = "finite directed limits, positive finite drift, and two to ten analyses for nonmonotone limits",
            context = list(kMax = plan$.design$kMax, lambda2 = plan$lambda2, directedBounds = unitBounds, interimDrift = drift),
            diagnosticId = "futility.counts_monotone_required")
    }

    target <- 1 - plan$getBeta()
    limit <- .getSampleSizeFutilityLimit(plan, unitBounds)
    scenario <- list(alternative = lambda1, parameter = "lambda1", functionName = "getSampleSizeCounts",
        slope = slope, correction = 0, informationPerSubject = 1 / variance)
    intervals <- NULL
    if (nonmonotone) {
        intervals <- if (plan$.design$kMax == 2L) {
            .getTwoStageTargetIntervals(plan, scenario, unitBounds[1L], limit, target)
        } else {
            .getMultistageTargetIntervals(plan, scenario, unitBounds, limit, target)
        }
        blocks <- .getFirstCountTargetBlock(plan, intervals, blockSize, scenario, limit, target)
    } else {
        blocks <- .getMonotoneCountTargetBlock(plan, blockSize, slope, 1 / variance, limit, target)
    }
    power <- .getCountSampleSizePower(plan, blocks * blockSize, slope, 1 / variance, fractions = c(0, 0.5, 1))
    return(list(n1 = blocks * block[1L], n2 = blocks * block[2L], intervals = intervals,
        curve = scenario, blockSize = blockSize, maximum = limit$maximum, bounds = as.numeric(plan$futilityBoundsZValueScale),
        information = plan$maxInformation, expectedInformation = power$averageSampleNumber / variance,
        reject = as.numeric(power$rejectPerStage[, 3L]), futility = as.numeric(power$futilityPerStage[, 3L]),
        achievedPower = power$overallReject[3L]))
}

.getCountSampleSizeFutilityScenarios <- function(plan, totalCases) {
    if (is.na(plan$fixedExposureTime)) {
        stopConflictingArguments("Effect-scale futility in count sample size planning requires fixedExposureTime.",
            functionName = "getSampleSizeCounts", parameter = "fixedExposureTime", value = plan$fixedExposureTime,
            relatedParameter = "futilityBoundsScale", relatedValue = plan$.design$futilityBoundsScale,
            constraint = "fixed individual exposure duration", diagnosticId = "futility.counts_sample_size_fixed_exposure")
    }
    ratios <- plan$allocationRatioPlanned
    if (!length(ratios) %in% c(1L, totalCases)) {
        stopArgumentLengthOutOfBounds("Supply one allocation ratio or one per rate scenario.",
            functionName = "getSampleSizeCounts", parameter = "allocationRatioPlanned", value = ratios,
            expectedLength = c(1L, totalCases), actualLength = length(ratios), constraint = "one ratio or one per scenario",
            diagnosticId = "futility.counts_allocation_length")
    }
    rates <- .getCountDataPlanningRates(plan, totalCases, ratios)
    plan$lambda1 <- rates$lambda1
    plan$lambda2 <- rates$lambda2[1L]
    .setDirectionUpperDesignPlan(plan)
    candidate <- plan$clone(deep = TRUE)
    candidate$.design <- plan$.design$clone(deep = TRUE)
    candidate$.design$directionUpper <- .getDirectionUpper(plan)
    scenarios <- Map(.getCountSampleSizeFutilityScenario, lambda1 = rates$lambda1, ratio = ratios,
        MoreArgs = list(plan = candidate))
    if (any(vapply(scenarios, .hasSampleSizeTargetIntervals, logical(1L)))) {
        rows <- Map(.getCountScenarioTargetIntervals, result = scenarios, index = seq_along(scenarios),
            ratio = ratios, MoreArgs = list(plan = candidate))
        plan$targetPowerIntervals <- do.call(rbind, rows)
        plan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
    }
    plan$futilityBoundsZValueScale <- do.call(cbind, lapply(scenarios, "[[", "bounds"))
    plan$futilityBoundsPValueScale <- stats::pnorm(-plan$futilityBoundsZValueScale)
    plan$rejectPerStage <- do.call(cbind, lapply(scenarios, "[[", "reject"))
    plan$futilityPerStage <- do.call(cbind, lapply(scenarios, "[[", "futility"))
    plan$futilityStop <- colSums(plan$futilityPerStage)
    plan$earlyStop <- plan$futilityStop + colSums(plan$rejectPerStage[-plan$.design$kMax, , drop = FALSE])
    plan$overallReject <- vapply(scenarios, "[[", numeric(1L), "achievedPower")
    for (field in c("futilityBoundsZValueScale", "futilityBoundsPValueScale", "rejectPerStage",
            "futilityPerStage", "futilityStop", "overallReject", "earlyStop")) {
        plan$.setParameterType(field, C_PARAM_GENERATED)
    }
    .hideFutilityStopsIfNotApplicable(plan)
    return(scenarios)
}
