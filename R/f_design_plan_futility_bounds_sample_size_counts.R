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

.getCountSampleSizePower <- function(designPlan, n, slope, informationPerSubject, fractions = 1) {
    designPlan$maxNumberOfSubjects <- n
    designPlan$maxInformation <- n * informationPerSubject
    .resolvePlanFutility(designPlan, "getSampleSizeCounts")
    result <- getPowerAndAverageSampleNumber(designPlan$.design, theta = fractions * slope, nMax = n)
    if (any(!is.finite(result$overallReject))) {
        stopRuntimeIssue("Power evaluation failed at total sample size ", n, ".",
            functionName = "getSampleSizeCounts", parameter = "lambda1", value = designPlan$lambda1,
            constraint = "finite rejection probabilities",
            context = list(maximumN = n, lambda2 = designPlan$lambda2), 
            diagnosticId = "futility.sample_size_power_evaluation")
    }
    return(result)
}

.getMonotoneCountTargetBlock <- function(designPlan, blockSize, slope, informationPerSubject, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    lower <- 0
    upper <- min(1, lastBlock)
    while (upper > 0) {
        power <- .getCountSampleSizePower(designPlan, upper * blockSize, slope, informationPerSubject)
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
        stopConflictingArguments("The target power cannot be reached at an ",
            "admissible allocation block for lambda1 = ", designPlan$lambda1, ".",
            functionName = "getSampleSizeCounts", 
            parameter = "lambda1", 
            value = designPlan$lambda1,
            relatedParameter = "futilityBounds", 
            relatedValue = designPlan$.design$futilityBounds,
            constraint = "target power attainable before the sample size or continuation limit",
            context = list(targetPower = target, maximumBlocks = lastBlock, blockSize = blockSize),
            diagnosticId = "futility.counts_target_unreachable")
    }
    while (upper - lower > 1) {
        middle <- floor((lower + upper) / 2)
        power <- .getCountSampleSizePower(designPlan, middle * blockSize, slope, informationPerSubject)
        if (power$overallReject >= target) {
            upper <- middle
        } else {
            lower <- middle
        }
    }
    return(upper)
}

.getFirstCountTargetBlock <- function(designPlan, intervals, blockSize, scenario, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    for (i in seq_len(nrow(intervals))) {
        # Check the neighbors of the lower root to handle rounding at a whole block.
        first <- max(1, floor(intervals$lower[i] / blockSize))
        last <- min(lastBlock, ceiling(intervals$upper[i] / blockSize), first + 2)
        if (first <= last) {
            for (blocks in seq(first, last)) {
                power <- .getCountSampleSizePower(designPlan, blocks * blockSize, scenario$slope, scenario$informationPerSubject)
                if (power$overallReject >= target) {
                    return(blocks)
                }
            }
        }
    }
    stopConflictingArguments(
        "No whole allocation block attains the target power for lambda1 = ", designPlan$lambda1, ".",
        functionName = "getSampleSizeCounts", 
        parameter = "allocationRatioPlanned", 
        value = designPlan$allocationRatioPlanned,
        relatedParameter = "lambda1", 
        relatedValue = designPlan$lambda1,
        constraint = "a target interval contains an admissible whole allocation block",
        context = list(targetPower = target, targetIntervals = intervals, blockSize = blockSize),
        diagnosticId = "futility.counts_no_target_block")
}

.getCountScenarioTargetIntervals <- function(result, index, designPlan, ratio, lambda2) {
    if (is.null(result$intervals)) {
        # In a mixed plan the monotone scenario also needs its continuous entry
        # point, which may lie between the selected block and its predecessor.
        scenario <- result$curve
        designPlan$lambda2 <- lambda2
        designPlan$lambda1 <- scenario$alternative
        designPlan$theta <- designPlan$lambda1 / designPlan$lambda2
        designPlan$allocationRatioPlanned <- ratio
        selected <- result$n1 + result$n2
        lower <- max(1, selected - result$blockSize)
        target <- 1 - designPlan$getBeta()
        if (.getSampleSizePowerResidual(log(lower), designPlan, scenario, target) < 0) {
            lower <- exp(.getOneDimensionalRoot(.getSampleSizePowerResidual, designPlan = designPlan, scenario = scenario,
                target = target, lower = log(lower), upper = log(selected), tolerance = 1e-12,
                callingFunctionInformation = scenario$functionName))
        }
        result$nMax <- lower
    }
    return(.getScenarioTargetIntervals(result, index, result$curve$alternative))
}

.getCountSampleSizeFutilityScenario <- function(designPlan, lambda1, lambda2, ratio) {
    designPlan$lambda2 <- lambda2
    block <- .getCountAllocationBlock(ratio)
    blockSize <- sum(block)
    designPlan$lambda1 <- lambda1
    designPlan$theta <- lambda1 / designPlan$lambda2
    designPlan$allocationRatioPlanned <- ratio
    variance <- .getVarianceEstimate(lambda1, designPlan$lambda2, ratio, designPlan$overdispersion,
        designPlan$accrualTime, designPlan$followUpTime, designPlan$fixedExposureTime, NA_real_, NA_real_)
    directedEffect <- (2 * .getDirectionUpper(designPlan) - 1) * log(designPlan$theta / designPlan$thetaH0)
    slope <- directedEffect / sqrt(variance)
    designPlan$maxNumberOfSubjects <- 1
    designPlan$maxInformation <- 1 / variance
    unitBounds <- as.numeric(.getDirectedPlanFutilityBounds(designPlan))
    drift <- slope * sqrt(head(designPlan$.design$informationRates, -1L))
    nonmonotone <- any(unitBounds > drift + 8 * .Machine$double.eps * abs(drift))
    if (!is.finite(slope) || slope <= 0 || any(!is.finite(unitBounds)) ||
            (nonmonotone && !designPlan$.design$kMax %in% 2:10)) {
        stopConflictingArguments(
            "Count sample size planning requires positive directed drift ",
            "and supports nonmonotone limits for two to ten analyses.",
            functionName = "getSampleSizeCounts", 
            parameter = "futilityBounds", 
            value = designPlan$.design$futilityBounds,
            relatedParameter = "lambda1", 
            relatedValue = lambda1,
            constraint = paste0("finite directed limits, positive finite drift, ",
                "and two to ten analyses for nonmonotone limits"),
            context = list(kMax = designPlan$.design$kMax, 
                lambda2 = designPlan$lambda2, directedBounds = unitBounds, interimDrift = drift),
            diagnosticId = "futility.counts_monotone_required")
    }

    target <- 1 - designPlan$getBeta()
    limit <- .getSampleSizeFutilityLimit(designPlan, unitBounds)
    scenario <- list(alternative = lambda1, parameter = "lambda1", functionName = "getSampleSizeCounts",
        slope = slope, correction = 0, informationPerSubject = 1 / variance)
    intervals <- NULL
    if (nonmonotone) {
        intervals <- if (designPlan$.design$kMax == 2L) {
            .getTwoStageTargetIntervals(designPlan, scenario, unitBounds[1L], limit, target)
        } else {
            .getMultistageTargetIntervals(designPlan, scenario, unitBounds, limit, target)
        }
        blocks <- .getFirstCountTargetBlock(designPlan, intervals, blockSize, scenario, limit, target)
    } else {
        blocks <- .getMonotoneCountTargetBlock(designPlan, blockSize, slope, 1 / variance, limit, target)
    }
    power <- .getCountSampleSizePower(designPlan, blocks * blockSize, slope, 1 / variance, fractions = c(0, 0.5, 1))
    return(list(n1 = blocks * block[1L], n2 = blocks * block[2L], intervals = intervals,
        curve = scenario, blockSize = blockSize, 
        maximum = limit$maximum, 
        bounds = as.numeric(designPlan$futilityBoundsZValueScale),
        information = designPlan$maxInformation, 
        expectedInformation = power$averageSampleNumber / variance,
        reject = as.numeric(power$rejectPerStage[, 3L]), 
        futility = as.numeric(power$futilityPerStage[, 3L]),
        achievedPower = power$overallReject[3L]))
}

.getCountSampleSizeFutilityScenarios <- function(designPlan, totalCases) {
    variable <- is.na(designPlan$fixedExposureTime)
    durationSearch <- variable && (!anyNA(designPlan$accrualIntensity) || 
        !is.na(designPlan$maxNumberOfSubjects)) &&
        !anyNA(designPlan$accrualTime) && is.na(designPlan$followUpTime) && designPlan$.design$kMax %in% 2:10
    if (variable && !durationSearch && 
            (!designPlan$.design$kMax %in% 2:10 || anyNA(designPlan$accrualTime) || 
            is.na(designPlan$followUpTime) ||
            !all(is.na(designPlan$accrualIntensity)) || !is.na(designPlan$maxNumberOfSubjects))) {
        stopConflictingArguments(
            "Variable-exposure block planning requires two to ten analyses, ",
            "accrualTime and followUpTime, with sample size to be determined.",
            functionName = "getSampleSizeCounts", 
            parameter = "futilityBoundsScale", 
            value = designPlan$.design$futilityBoundsScale,
            relatedParameter = "followUpTime", 
            relatedValue = designPlan$followUpTime,
            constraint = "two to ten analyses with specified uniform accrual duration and follow-up",
            context = list(kMax = designPlan$.design$kMax, 
                accrualTime = designPlan$accrualTime, accrualIntensity = designPlan$accrualIntensity,
                maxNumberOfSubjects = designPlan$maxNumberOfSubjects), 
            diagnosticId = "futility.counts_variable_block_plan")
    }
    ratios <- designPlan$allocationRatioPlanned
    if (!length(ratios) %in% c(1L, totalCases)) {
        stopArgumentLengthOutOfBounds("Supply one allocation ratio or one per rate scenario.",
            functionName = "getSampleSizeCounts", 
            parameter = "allocationRatioPlanned", 
            value = ratios,
            expectedLength = c(1L, totalCases), 
            actualLength = length(ratios), 
            constraint = "one ratio or one per scenario",
            diagnosticId = "futility.counts_allocation_length")
    }
    rates <- .getCountDataPlanningRates(designPlan, totalCases, ratios)
    designPlan$lambda1 <- rates$lambda1
    designPlan$lambda2 <- if (length(unique(rates$lambda2)) == 1L) {
        rates$lambda2[1L]
    } else {
        rates$lambda2
    }
    .setDirectionUpperDesignPlan(designPlan)
    candidate <- designPlan$clone(deep = TRUE)
    candidate$.design <- designPlan$.design$clone(deep = TRUE)
    candidate$.design$directionUpper <- .getDirectionUpper(designPlan)
    solveScenario <- if (durationSearch) {
        .getCountDurationScenario
    } else if (variable) {
        .getVariableExposureCountScenario
    } else {
        .getCountSampleSizeFutilityScenario
    }
    scenarios <- Map(solveScenario, lambda1 = rates$lambda1, lambda2 = rates$lambda2, ratio = ratios,
        MoreArgs = list(designPlan = candidate))
    if (durationSearch) {
        designPlan$followUpTime <- vapply(scenarios, "[[", numeric(1L), "followUp")
        designPlan$.setParameterType("followUpTime", C_PARAM_GENERATED)
    } else if (variable) {
        rows <- lapply(seq_along(scenarios), function(i) {
            return(data.frame(scenario = i, alternative = rates$lambda1[i], scenarios[[i]]$blockIntervals))
        })
        designPlan$targetPowerBlockIntervals <- do.call(rbind, rows)
        designPlan$.setParameterType("targetPowerBlockIntervals", C_PARAM_GENERATED)
    } else if (any(vapply(scenarios, .hasSampleSizeTargetIntervals, logical(1L)))) {
        rows <- Map(.getCountScenarioTargetIntervals, result = scenarios, index = seq_along(scenarios),
            ratio = ratios, lambda2 = rates$lambda2, MoreArgs = list(designPlan = candidate))
        designPlan$targetPowerIntervals <- do.call(rbind, rows)
        designPlan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
    }
    designPlan$futilityBoundsZValueScale <- do.call(cbind, lapply(scenarios, "[[", "bounds"))
    designPlan$futilityBoundsPValueScale <- stats::pnorm(-designPlan$futilityBoundsZValueScale)
    designPlan$rejectPerStage <- do.call(cbind, lapply(scenarios, "[[", "reject"))
    designPlan$futilityPerStage <- do.call(cbind, lapply(scenarios, "[[", "futility"))
    designPlan$futilityStop <- colSums(designPlan$futilityPerStage)
    designPlan$earlyStop <- designPlan$futilityStop + 
        colSums(designPlan$rejectPerStage[-designPlan$.design$kMax, , drop = FALSE])
    designPlan$overallReject <- vapply(scenarios, "[[", numeric(1L), "achievedPower")
    for (field in c("futilityBoundsZValueScale", "futilityBoundsPValueScale", "rejectPerStage",
            "futilityPerStage", "futilityStop", "overallReject", "earlyStop")) {
        designPlan$.setParameterType(field, C_PARAM_GENERATED)
    }
    .hideFutilityStopsIfNotApplicable(designPlan)
    return(scenarios)
}

# After clipping has fixed all quadrature grids, the first-look marginal
# probabilities still enter the second-look rejection probability. Bound that
# contribution across future blocks using the same recursion as the power plan.
.getCountBlockTailPower <- function(bounds, critical, drift, rates, efficacy, minimum) {
    lower <- bounds - utils::head(drift, -1L)
    lower[bounds <= C_FUTILITY_BOUNDS_DEFAULT] <- C_FUTILITY_BOUNDS_DEFAULT
    upper <- critical - drift
    if (any(lower > C_FUTILITY_BOUNDS_DEFAULT) ||
            any(is.finite(upper) & upper > C_FUTILITY_BOUNDS_DEFAULT)) {
        return(NA_real_)
    }

    if (bounds[1L] > C_FUTILITY_BOUNDS_DEFAULT) {
        if (!minimum) {
            lower[1L] <- -Inf
        } else if (bounds[1L] < 0) {
            # A negative raw limit can reach the disabled-bound sentinel.
            lower[1L] <- C_FUTILITY_BOUNDS_DEFAULT
        }
    }
    if (minimum && is.finite(upper[1L])) {
        upper[1L] <- -Inf
    }
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(lower, C_FUTILITY_BOUNDS_DEFAULT), upper), rates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[efficacy]))
}

.getVariableExposureCountScenario <- function(designPlan, lambda1, lambda2, ratio) {
    designPlan$lambda2 <- lambda2
    designPlan$lambda1 <- lambda1
    designPlan$theta <- lambda1 / designPlan$lambda2
    designPlan$allocationRatioPlanned <- ratio
    block <- .getCountAllocationBlock(ratio)
    size <- sum(block)
    effect <- (2 * .getDirectionUpper(designPlan) - 1) * log(designPlan$theta / designPlan$thetaH0)
    if (!is.finite(effect) || effect <= 0) {
        stopConflictingArguments("The alternative rate must lie in the rejection direction.",
            functionName = "getSampleSizeCounts", 
            parameter = "lambda1", 
            value = lambda1,
            relatedParameter = "thetaH0", 
            relatedValue = designPlan$thetaH0,
            constraint = "finite positive directed log rate ratio", 
            context = list(lambda2 = designPlan$lambda2),
            diagnosticId = "futility.counts_block_direction")
    }
    critical <- .getCriticalValues(designPlan$.design)
    rates <- designPlan$.design$informationRates
    boundLimit <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE, utils::head(critical, -1L) - 0.01)
    efficacy <- .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, rep(TRUE, length(rates))) == 1
    target <- 1 - designPlan$getBeta()
    first <- last <- numeric()
    inInterval <- FALSE
    m <- 1
    repeat {
        n <- m * size
        if (n > .Machine$integer.max) {
            stopRuntimeIssue("The block search exceeded the representable sample size.",
                functionName = "getSampleSizeCounts", constraint = "all target block intervals resolved",
                context = list(block = m, allocation = block, lambda1 = lambda1),
                diagnosticId = "futility.counts_block_resolution")
        }
        designPlan$maxNumberOfSubjects <- n
        information <- .getFisherInformationCountDataFinal(designPlan, lambda1, designPlan$lambda2, ratio, n)
        designPlan$maxInformation <- information
        bound <- as.numeric(.getDirectedPlanFutilityBounds(designPlan))
        if (!is.finite(information) || information <= 0 || any(!is.finite(bound))) {
            stopRuntimeIssue("Nonfinite block information or futility limit in count planning.",
                functionName = "getSampleSizeCounts", 
                constraint = "positive finite information and finite Z limit",
                context = list(block = m, lambda1 = lambda1, 
                    information = information, bound = bound),
                diagnosticId = "futility.counts_block_information")
        }
        # At a positive limit the information evaluated at the boundary rate
        # increases with block count, so no later block can restore feasibility.
        if (any(bound > boundLimit)) {
            break
        }
        .setPowerFutilityScenario(designPlan$.design, bound)
        slope <- effect / sqrt(n / information)
        power <- getPowerAndAverageSampleNumber(designPlan$.design, 
            theta = slope, nMax = n)$overallReject
        if (!is.finite(power)) {
            stopRuntimeIssue("Power evaluation failed at total sample size ", n, ".",
                functionName = "getSampleSizeCounts", parameter = "lambda1", value = lambda1,
                constraint = "finite rejection probabilities",
                context = list(maximumN = n, block = m, lambda2 = designPlan$lambda2),
                diagnosticId = "futility.sample_size_power_evaluation")
        }
        meets <- power >= target
        if (meets && !inInterval) {
            first <- c(first, m)
        } else if (!meets && inInterval) {
            last <- c(last, m - 1)
        }
        inInterval <- meets

        # Each old recruitment index moves earlier or stays put as a group
        # grows. Information and positive drift therefore cannot decrease.
        # With a nonpositive bound there is no upper feasibility limit.
        if (all(bound <= 0)) {
            drift <- effect * sqrt(information * rates)
            if (efficacy[1L] && meets && stats::pnorm(drift[1L] - critical[1L]) >= target) {
                last <- c(last, Inf)
                break
            }
            if (!efficacy[1L]) {
                tailPower <- .getCountBlockTailPower(bound, critical, drift, rates, efficacy, minimum = meets)
                if (is.finite(tailPower) && (tailPower >= target) == meets) {
                    if (meets) {
                        last <- c(last, Inf)
                    }
                    break
                }
            }
        }
        m <- m + 1
    }
    if (length(last) < length(first)) {
        last <- c(last, m - 1)
    }
    if (!length(first)) {
        stopConflictingArguments("No whole allocation block attains the ",
            "target power for lambda1 = ", lambda1, ".",
            functionName = "getSampleSizeCounts", 
            parameter = "allocationRatioPlanned", 
            value = ratio,
            relatedParameter = "lambda1", 
            relatedValue = lambda1, 
            constraint = "target power attainable at an admissible block",
            context = list(targetPower = target, blockSize = size), 
            diagnosticId = "futility.counts_no_target_block")
    }
    n <- first[1L] * size
    information <- .getFisherInformationCountDataFinal(designPlan, lambda1, designPlan$lambda2, ratio, n)
    power <- .getCountSampleSizePower(designPlan, n, effect / sqrt(n / information), information / n, fractions = c(0, 0.5, 1))
    return(list(n1 = first[1L] * block[1L], n2 = first[1L] * block[2L],
        blockIntervals = data.frame(firstBlock = first, lastBlock = last, lower = first * size, upper = last * size),
        bounds = as.numeric(designPlan$futilityBoundsZValueScale), information = information,
        expectedInformation = power$averageSampleNumber * (information / n),
        reject = as.numeric(power$rejectPerStage[, 3L]), futility = as.numeric(power$futilityPerStage[, 3L]),
        achievedPower = power$overallReject[3L]))
}
