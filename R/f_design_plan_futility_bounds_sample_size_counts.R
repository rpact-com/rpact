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

#'
#' @title
#' Reduce a Count Allocation Ratio to a Whole Block
#'
#' @description
#' Uses continued-fraction convergents to find the reduced integer
#' allocation. Accepts a block only if its quotient exactly reproduces the
#' supplied R value.
#'
#' @noRd
#'
.getCountAllocationBlock <- function(allocationRatioPlanned) {
    previousConvergent <- c(0, 1)
    currentConvergent <- c(1, 0)
    remainder <- allocationRatioPlanned
    while (is.finite(remainder) && allocationRatioPlanned > 0) {
        integerPart <- floor(remainder)
        block <- integerPart * currentConvergent + previousConvergent
        if (sum(block) > .Machine$integer.max) {
            break
        }
        if (block[1L] / block[2L] == allocationRatioPlanned) {
            return(block)
        }
        previousConvergent <- currentConvergent
        currentConvergent <- block
        remainder <- 1 / (remainder - integerPart)
    }
    stopIllegalArgument("Specify a fixed positive allocation ratio representable by an integer allocation block.",
        functionName = "getSampleSizeCounts", parameter = "allocationRatioPlanned",
            value = allocationRatioPlanned,
        constraint = "positive ratio with a representable whole-subject allocation block",
        diagnosticId = "futility.counts_allocation_block")
}

#'
#' @title
#' Evaluate Count Power at a Sample Size
#'
#' @description
#' Updates the count plan at the candidate sample size, resolves its futility
#' bounds and computes rejection probabilities.
#'
#' @noRd
#'
.getCountSampleSizePower <- function(designPlan, sampleSize, slope, informationPerSubject, fractions = 1) {
    designPlan$maxNumberOfSubjects <- sampleSize
    designPlan$maxInformation <- sampleSize * informationPerSubject
    .resolvePlanFutility(designPlan, "getSampleSizeCounts")
    result <- getPowerAndAverageSampleNumber(designPlan$.design, theta = fractions * slope, nMax = sampleSize)
    if (any(!is.finite(result$overallReject))) {
        stopRuntimeIssue("Power evaluation failed at total sample size ", sampleSize, ".",
            functionName = "getSampleSizeCounts", parameter = "lambda1", value = designPlan$lambda1,
            constraint = "finite rejection probabilities",
            context = list(maximumN = sampleSize, lambda2 = designPlan$lambda2),
            diagnosticId = "futility.sample_size_power_evaluation")
    }
    return(result)
}

#'
#' @title
#' Find the First Count Block with Monotone Power
#'
#' @description
#' Brackets the target by doubling the number of blocks and bisects the
#' bracket to find the first attainable allocation.
#'
#' @noRd
#'
.getMonotoneCountTargetBlock <- function(designPlan, blockSize, slope, informationPerSubject, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    lowerBlock <- 0
    upperBlock <- min(1, lastBlock)
    while (upperBlock > 0) {
        power <- .getCountSampleSizePower(designPlan, upperBlock * blockSize, slope, informationPerSubject)
        if (power$overallReject >= target) {
            break
        }
        lowerBlock <- upperBlock
        upperBlock <- min(2 * upperBlock, lastBlock)
        if (lowerBlock == upperBlock) {
            break
        }
    }
    if (lowerBlock == upperBlock) {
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
    while (upperBlock - lowerBlock > 1) {
        middleBlock <- floor((lowerBlock + upperBlock) / 2)
        power <- .getCountSampleSizePower(designPlan, middleBlock * blockSize, slope, informationPerSubject)
        if (power$overallReject >= target) {
            upperBlock <- middleBlock
        } else {
            lowerBlock <- middleBlock
        }
    }
    return(upperBlock)
}

#'
#' @title
#' Find the First Count Block in Target Intervals
#'
#' @description
#' Checks whole blocks near each continuous interval's lower root to account
#' for rounding at a whole allocation block.
#'
#' @noRd
#'
.getFirstCountTargetBlock <- function(designPlan, intervals, blockSize, scenario, limit, target) {
    lastBlock <- floor(min(limit$maximum, .Machine$integer.max) / blockSize)
    for (intervalIndex in seq_len(nrow(intervals))) {
        firstBlock <- max(1, floor(intervals$lower[intervalIndex] / blockSize))
        lastCandidateBlock <- min(lastBlock, ceiling(intervals$upper[intervalIndex] / blockSize),
            firstBlock + 2)
        if (firstBlock <= lastCandidateBlock) {
            for (blocks in seq(firstBlock, lastCandidateBlock)) {
                power <- .getCountSampleSizePower(designPlan, blocks * blockSize, scenario$slope,
                    scenario$informationPerSubject)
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

#'
#' @title
#' Get Target Intervals for a Count Scenario
#'
#' @description
#' For monotone scenarios in a mixed plan, finds the continuous entry point
#' between the selected whole block and its predecessor if needed.
#'
#' @noRd
#'
.getCountScenarioTargetIntervals <- function(result, index, designPlan, ratio, lambda2) {
    if (is.null(result$intervals)) {
        scenario <- result$curve
        designPlan$lambda2 <- lambda2
        designPlan$lambda1 <- scenario$alternative
        designPlan$theta <- designPlan$lambda1 / designPlan$lambda2
        designPlan$allocationRatioPlanned <- ratio
        selectedSampleSize <- result$n1 + result$n2
        lowerSampleSize <- max(1, selectedSampleSize - result$blockSize)
        target <- 1 - designPlan$getBeta()
        if (.getSampleSizePowerResidual(log(lowerSampleSize), designPlan, scenario, target) < 0) {
            lowerSampleSize <- exp(.getOneDimensionalRoot(.getSampleSizePowerResidual,
                designPlan = designPlan, scenario = scenario,
                target = target, lower = log(lowerSampleSize), upper = log(selectedSampleSize),
                    tolerance = 1e-12,
                callingFunctionInformation = scenario$functionName))
        }
        result$nMax <- lowerSampleSize
    }
    return(.getScenarioTargetIntervals(result, index, result$curve$alternative))
}

#'
#' @title
#' Plan Fixed-Exposure Counts with Futility
#'
#' @description
#' Finds the first whole allocation block attaining target power and
#' evaluates that stopping rule at the null and planning alternatives.
#'
#' @noRd
#'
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
    power <- .getCountSampleSizePower(designPlan, blocks * blockSize, slope, 1 / variance,
        fractions = c(0, 0.5, 1))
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

#'
#' @title
#' Plan Count Sample Sizes with Futility
#'
#' @description
#' Solves each rate scenario on a copy of the input plan and records the
#' futility limits, stopping probabilities and applicable target intervals.
#'
#' @noRd
#'
.getCountSampleSizeFutilityScenarios <- function(designPlan, totalCases) {
    variableExposure <- is.na(designPlan$fixedExposureTime)
    searchFollowUp <- variableExposure && (!anyNA(designPlan$accrualIntensity) ||
        !is.na(designPlan$maxNumberOfSubjects)) &&
        !anyNA(designPlan$accrualTime) && is.na(designPlan$followUpTime) && designPlan$.design$kMax %in% 2:10
    if (variableExposure && !searchFollowUp &&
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
    allocationRatioPlanned <- designPlan$allocationRatioPlanned
    if (!length(allocationRatioPlanned) %in% c(1L, totalCases)) {
        stopArgumentLengthOutOfBounds("Supply one allocation ratio or one per rate scenario.",
            functionName = "getSampleSizeCounts",
            parameter = "allocationRatioPlanned",
            value = allocationRatioPlanned,
            expectedLength = c(1L, totalCases),
            actualLength = length(allocationRatioPlanned),
            constraint = "one ratio or one per scenario",
            diagnosticId = "futility.counts_allocation_length")
    }
    planningRates <- .getCountDataPlanningRates(designPlan, totalCases, allocationRatioPlanned)
    designPlan$lambda1 <- planningRates$lambda1
    designPlan$lambda2 <- if (length(unique(planningRates$lambda2)) == 1L) {
        planningRates$lambda2[1L]
    } else {
        planningRates$lambda2
    }
    .setDirectionUpperDesignPlan(designPlan)
    candidate <- designPlan$clone(deep = TRUE)
    candidate$.design <- designPlan$.design$clone(deep = TRUE)
    candidate$.design$directionUpper <- .getDirectionUpper(designPlan)
    solveScenario <- if (searchFollowUp) {
        .getCountDurationScenario
    } else if (variableExposure) {
        .getVariableExposureCountScenario
    } else {
        .getCountSampleSizeFutilityScenario
    }
    scenarios <- Map(solveScenario, lambda1 = planningRates$lambda1, lambda2 = planningRates$lambda2,
        ratio = allocationRatioPlanned,
        MoreArgs = list(designPlan = candidate))
    if (searchFollowUp) {
        designPlan$followUpTime <- vapply(scenarios, "[[", numeric(1L), "followUp")
        designPlan$.setParameterType("followUpTime", C_PARAM_GENERATED)
    } else if (variableExposure) {
        rows <- lapply(seq_along(scenarios), function(scenarioIndex) {
            return(data.frame(
                scenario = scenarioIndex,
                alternative = planningRates$lambda1[scenarioIndex],
                scenarios[[scenarioIndex]]$blockIntervals
            ))
        })
        designPlan$targetPowerBlockIntervals <- do.call(rbind, rows)
        designPlan$.setParameterType("targetPowerBlockIntervals", C_PARAM_GENERATED)
    } else if (any(vapply(scenarios, .hasSampleSizeTargetIntervals, logical(1L)))) {
        rows <- Map(.getCountScenarioTargetIntervals, result = scenarios, index = seq_along(scenarios),
            ratio = allocationRatioPlanned, lambda2 = planningRates$lambda2,
                MoreArgs = list(designPlan = candidate))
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

#'
#' @title
#' Bound Tail Power for Future Count Blocks
#'
#' @description
#' Once clipping fixes the quadrature grids, first-analysis marginal
#' probabilities still contribute to later rejection. Bounds that
#' contribution using the power plan's probability recursion.
#'
#' @param minimum Whether to return a lower bound. If false, returns an upper
#'   bound.
#'
#' @return A power bound, or `NA_real_` if clipping has not fixed the grids.
#'
#' @noRd
#'
.getCountBlockTailPower <- function(bounds, criticalValues, drift, informationRates, efficacyMask, minimum) {
    centeredFutilityBounds <- bounds - utils::head(drift, -1L)
    centeredFutilityBounds[bounds <= C_FUTILITY_BOUNDS_DEFAULT] <- C_FUTILITY_BOUNDS_DEFAULT
    centeredEfficacyBounds <- criticalValues - drift
    if (any(centeredFutilityBounds > C_FUTILITY_BOUNDS_DEFAULT) ||
            any(is.finite(centeredEfficacyBounds) & centeredEfficacyBounds > C_FUTILITY_BOUNDS_DEFAULT)) {
        return(NA_real_)
    }

    if (bounds[1L] > C_FUTILITY_BOUNDS_DEFAULT) {
        if (!minimum) {
            centeredFutilityBounds[1L] <- -Inf
        } else if (bounds[1L] < 0) {
            # A negative raw limit can reach the disabled-bound sentinel.
            centeredFutilityBounds[1L] <- C_FUTILITY_BOUNDS_DEFAULT
        }
    }
    if (minimum && is.finite(centeredEfficacyBounds[1L])) {
        centeredEfficacyBounds[1L] <- -Inf
    }
    probabilities <- .getGroupSequentialProbabilities(
        rbind(c(centeredFutilityBounds, C_FUTILITY_BOUNDS_DEFAULT), centeredEfficacyBounds), informationRates)
    return(sum((probabilities[3L, ] - probabilities[2L, ])[efficacyMask]))
}

#'
#' @title
#' Plan Variable-Exposure Counts with Futility
#'
#' @description
#' Searches feasible whole allocation blocks for target-power intervals with
#' variable exposure and evaluates the earliest attaining block.
#'
#' @noRd
#'
.getVariableExposureCountScenario <- function(designPlan, lambda1, lambda2, ratio) {
    designPlan$lambda2 <- lambda2
    designPlan$lambda1 <- lambda1
    designPlan$theta <- lambda1 / designPlan$lambda2
    designPlan$allocationRatioPlanned <- ratio
    block <- .getCountAllocationBlock(ratio)
    blockSize <- sum(block)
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
    criticalValues <- .getCriticalValues(designPlan$.design)
    informationRates <- designPlan$.design$informationRates
    boundLimit <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE, utils::head(criticalValues, -1L) - 0.01)
    efficacy <- .getNoEarlyEfficacyZeroCorrectedValues(designPlan$.design, rep(TRUE,
        length(informationRates))) == 1
    target <- 1 - designPlan$getBeta()
    firstBlocks <- lastBlocks <- numeric()
    inInterval <- FALSE
    blockCount <- 1
    repeat {
        sampleSize <- blockCount * blockSize
        if (sampleSize > .Machine$integer.max) {
            stopRuntimeIssue("The block search exceeded the representable sample size.",
                functionName = "getSampleSizeCounts", constraint = "all target block intervals resolved",
                context = list(block = blockCount, allocation = block, lambda1 = lambda1),
                diagnosticId = "futility.counts_block_resolution")
        }
        designPlan$maxNumberOfSubjects <- sampleSize
        information <- .getFisherInformationCountDataFinal(designPlan, lambda1, designPlan$lambda2,
            ratio, sampleSize)
        designPlan$maxInformation <- information
        futilityBounds <- as.numeric(.getDirectedPlanFutilityBounds(designPlan))
        if (!is.finite(information) || information <= 0 || any(!is.finite(futilityBounds))) {
            stopRuntimeIssue("Nonfinite block information or futility limit in count planning.",
                functionName = "getSampleSizeCounts",
                constraint = "positive finite information and finite Z limit",
                context = list(block = blockCount, lambda1 = lambda1,
                    information = information, bound = futilityBounds),
                diagnosticId = "futility.counts_block_information")
        }
        # At a positive limit the information evaluated at the boundary rate
        # increases with block count, so no later block can restore feasibility.
        if (any(futilityBounds > boundLimit)) {
            break
        }
        .setPowerFutilityScenario(designPlan$.design, futilityBounds)
        slope <- effect / sqrt(sampleSize / information)
        power <- getPowerAndAverageSampleNumber(designPlan$.design,
            theta = slope, nMax = sampleSize)$overallReject
        if (!is.finite(power)) {
            stopRuntimeIssue("Power evaluation failed at total sample size ", sampleSize, ".",
                functionName = "getSampleSizeCounts", parameter = "lambda1", value = lambda1,
                constraint = "finite rejection probabilities",
                context = list(maximumN = sampleSize, block = blockCount, lambda2 = designPlan$lambda2),
                diagnosticId = "futility.sample_size_power_evaluation")
        }
        attainsTarget <- power >= target
        if (attainsTarget && !inInterval) {
            firstBlocks <- c(firstBlocks, blockCount)
        } else if (!attainsTarget && inInterval) {
            lastBlocks <- c(lastBlocks, blockCount - 1)
        }
        inInterval <- attainsTarget

        # Each old recruitment index moves earlier or stays put as a group
        # grows. Information and positive drift therefore cannot decrease.
        # With a nonpositive bound there is no upper feasibility limit.
        if (all(futilityBounds <= 0)) {
            drift <- effect * sqrt(information * informationRates)
            if (efficacy[1L] && attainsTarget && stats::pnorm(drift[1L] - criticalValues[1L]) >= target) {
                lastBlocks <- c(lastBlocks, Inf)
                break
            }
            if (!efficacy[1L]) {
                tailPower <- .getCountBlockTailPower(futilityBounds, criticalValues, drift, informationRates,
                    efficacy, minimum = attainsTarget)
                if (is.finite(tailPower) && (tailPower >= target) == attainsTarget) {
                    if (attainsTarget) {
                        lastBlocks <- c(lastBlocks, Inf)
                    }
                    break
                }
            }
        }
        blockCount <- blockCount + 1
    }
    if (length(lastBlocks) < length(firstBlocks)) {
        lastBlocks <- c(lastBlocks, blockCount - 1)
    }
    if (!length(firstBlocks)) {
        stopConflictingArguments("No whole allocation block attains the ",
            "target power for lambda1 = ", lambda1, ".",
            functionName = "getSampleSizeCounts",
            parameter = "allocationRatioPlanned",
            value = ratio,
            relatedParameter = "lambda1",
            relatedValue = lambda1,
            constraint = "target power attainable at an admissible block",
            context = list(targetPower = target, blockSize = blockSize),
            diagnosticId = "futility.counts_no_target_block")
    }
    sampleSize <- firstBlocks[1L] * blockSize
    information <- .getFisherInformationCountDataFinal(designPlan, lambda1, designPlan$lambda2,
        ratio, sampleSize)
    power <- .getCountSampleSizePower(designPlan, sampleSize, effect / sqrt(sampleSize / information),
        information / sampleSize, fractions = c(0, 0.5, 1))
    return(list(n1 = firstBlocks[1L] * block[1L], n2 = firstBlocks[1L] * block[2L],
        blockIntervals = data.frame(firstBlock = firstBlocks, lastBlock = lastBlocks,
            lower = firstBlocks * blockSize, upper = lastBlocks * blockSize),
        bounds = as.numeric(designPlan$futilityBoundsZValueScale), information = information,
        expectedInformation = power$averageSampleNumber * (information / sampleSize),
        reject = as.numeric(power$rejectPerStage[, 3L]), futility = as.numeric(power$futilityPerStage[, 3L]),
        achievedPower = power$overallReject[3L]))
}
