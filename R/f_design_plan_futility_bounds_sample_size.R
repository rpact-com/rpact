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

#' @include f_design_plan_means.R
NULL

.assertSampleSizeFutilitySupported <- function(designPlan, functionName) {
    if (.isTrialDesignPlanRates(designPlan) && !isTRUE(designPlan$normalApproximation)) {
        .assertExactRatesDesign(designPlan, functionName)
    }
    if (.isTrialDesignPlanMeans(designPlan) && !designPlan$normalApproximation) {
        .assertMeansTFutilityModel(designPlan)
        design <- designPlan$.design
        bounds <- .getMeansTDirectedEffects(designPlan)
        if (any(bounds != 0) && (!design$kMax %in% 2:10 ||
                (!is.null(design$delayedInformation) && !anyNA(design$delayedInformation)))) {
            stopConflictingArguments("Nonzero directed futility bounds require a plan without delayed information ",
                "and with two to ten analyses.",
                functionName = functionName, 
                parameter = "futilityBounds", 
                value = design$futilityBounds,
                relatedParameter = "normalApproximation", 
                relatedValue = designPlan$normalApproximation,
                constraint = "two to ten analyses and no delayed information",
                context = list(groups = designPlan$groups, kMax = design$kMax, directedEffects = bounds),
                diagnosticId = "futility.means_t_positive_bounds_scope")
        }
    }
    if (designPlan$groups == 2L && designPlan$allocationRatioPlanned == 0) {
        stopConflictingArguments("Specify a positive allocation ratio for plan-dependent futility.",
            functionName = functionName, 
            parameter = "allocationRatioPlanned", 
            value = designPlan$allocationRatioPlanned,
            relatedParameter = "futilityBoundsScale", 
            relatedValue = designPlan$.design$futilityBoundsScale,
            constraint = "fixed positive allocation ratio", 
            diagnosticId = "futility.fixed_allocation_required")
    }
}

# All candidate evaluations use a private, single-alternative planning object.
.setSampleSizeFutilityInformation <- function(designPlan, nMax) {
    cumulative <- matrix(nMax * designPlan$.design$informationRates, ncol = 1L)
    if (.isTrialDesignPlanSurvival(designPlan)) {
        designPlan$cumulativeEventsPerStage <- cumulative
    } else {
        designPlan$maxNumberOfSubjects <- nMax
        designPlan$numberOfSubjects <- cumulative
    }
}

.setSampleSizeFutilityCandidate <- function(designPlan, nMax, functionName) {
    .setSampleSizeFutilityInformation(designPlan, nMax)
    .resolvePlanFutility(designPlan, functionName)
}

.getSampleSizeFutilityDrift <- function(designPlan, scenario, nMax, fractions = 1) {
    if (.isTrialDesignPlanMeans(designPlan) && !designPlan$normalApproximation) {
        alternatives <- designPlan$thetaH0 + fractions * (scenario$alternative - designPlan$thetaH0)
        return(.getMeansPowerDrift(designPlan, alternatives))
    }
    return(fractions * (scenario$slope + scenario$correction / sqrt(nMax)))
}

.getSampleSizePowerResidual <- function(logN, designPlan, scenario, target) {
    nMax <- exp(logN)
    if (.isTrialDesignPlanCountData(designPlan)) {
        power <- .getCountSampleSizePower(designPlan, nMax, scenario$slope, scenario$informationPerSubject)
        return(power$overallReject - target)
    }
    .setSampleSizeFutilityCandidate(designPlan, nMax, scenario$functionName)
    theta <- .getSampleSizeFutilityDrift(designPlan, scenario, nMax)
    result <- getPowerAndAverageSampleNumber(designPlan$.design, theta = theta, nMax = nMax)
    if (!is.finite(result$overallReject)) {
        stopRuntimeIssue("Power evaluation failed for alternative ", scenario$alternative, " at N = ", nMax, ".",
            functionName = scenario$functionName, 
            parameter = scenario$parameter, 
            value = scenario$alternative,
            constraint = "finite rejection probability",
            context = list(maximumN = nMax, targetPower = target), 
            diagnosticId = "futility.sample_size_power_evaluation")
    }
    return(result$overallReject - target)
}

.getSampleSizeFutilityLimit <- function(designPlan, unitBounds) {
    # Under normal approximation each active Z boundary grows with sqrt(N).
    # Both the efficacy gap and the design's upper Z limit must be respected.
    critical <- .getCriticalValues(designPlan$.design, seq_along(unitBounds))
    limits <- rep(Inf, length(unitBounds))
    positive <- unitBounds > 0
    maximumZ <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE, critical - 0.01)
    limits[positive] <- (maximumZ[positive] / unitBounds[positive])^2
    stage <- which.min(limits)
    return(list(maximum = limits[stage], stage = stage, maximumZ = maximumZ[stage]))
}

.getRatesFutilityBoundsDescription <- function(design) {
    return(paste0("With 'futilityBounds' = c(", paste(design$futilityBounds, collapse = ", "),
        ") on the '", design$futilityBoundsScale, "' scale, "))
}

.stopUnreachableSampleSizePower <- function(designPlan, scenario, limit, target, power) {
    if (isTRUE(limit$enrollmentLimited)) {
        stopConflictingArguments("Target power ", target, " cannot be reached for hazard ratio ",
            scenario$alternative, " within the attainable number of events for the specified enrollment.",
            functionName = scenario$functionName, 
            parameter = "maxNumberOfSubjects", 
            value = designPlan$nFixed[1L],
            relatedParameter = scenario$parameter, 
            relatedValue = scenario$alternative,
            constraint = "target power attainable within the enrollment-limited event count",
            context = list(maximumEvents = limit$maximum, 
                targetPower = target, achievedPower = power),
            diagnosticId = "futility.sample_size_target_unreachable")
    }
    if (.isTrialDesignPlanRates(designPlan)) {
        design <- designPlan$.design
        rates <- paste0("'pi1' = ", scenario$alternative)
        if (designPlan$groups == 2L) {
            rates <- paste0(rates, ", 'pi2' = ", designPlan$pi2)
        }
        detail <- ""
        context <- list(
            futilityBoundsScale = design$futilityBoundsScale, 
            targetPower = target,
            achievedPower = power, 
            maximumN = limit$maximum, 
            thetaH0 = designPlan$thetaH0)
        if (designPlan$groups == 2L) {
            context$pi2 <- designPlan$pi2
        }
        if (is.finite(limit$maximum)) {
            stage <- limit$stage
            context$stage <- stage
            context$inputBound <- design$futilityBounds[stage]
            sign <- ifelse(.getDirectionUpper(designPlan), 1, -1)
            context$futilityZ <- sign * limit$maximumZ
            context$efficacyZ <- sign * .getCriticalValues(design, stage)
            detail <- paste0(" Analysis ", stage, 
                " limits the sample size: the input bound of ", context$inputBound,
                " corresponds to futility Z = ", signif(context$futilityZ, 6),
                " at the largest admissible sample size (efficacy Z = ", signif(context$efficacyZ, 6), ").")
        }
        stopConflictingArguments("'futilityBounds' (", 
            paste(design$futilityBounds, collapse = ", "),
            ") on the '", design$futilityBoundsScale, 
            "' scale: no admissible sample size attains the target power of ",
            100 * target, "% for ", rates, " and 'thetaH0' = ", designPlan$thetaH0,
            ".", detail, " Consider less stringent futility bounds.",
            functionName = scenario$functionName, 
            parameter = "futilityBounds", 
            value = design$futilityBounds,
            relatedParameter = scenario$parameter, 
            relatedValue = scenario$alternative,
            constraint = "target power attainable in the admissible sample size range",
            context = context, 
            diagnosticId = "futility.sample_size_target_unreachable")
    }
    stopConflictingArguments("Target power ", target, 
        " cannot be reached for alternative ", scenario$alternative,
        " within the continuation region at stage ", limit$stage, ".",
        functionName = scenario$functionName, 
        parameter = "futilityBounds", 
        value = designPlan$.design$futilityBounds,
        relatedParameter = scenario$parameter, 
        relatedValue = scenario$alternative,
        constraint = "target power attainable before a futility boundary reaches its upper limit",
        context = list(stage = limit$stage, maximumN = limit$maximum, 
            targetPower = target, achievedPower = power),
        diagnosticId = "futility.sample_size_target_unreachable")
}

.solveSampleSizeWithFutility <- function(designPlan, scenario, initialN, limit, target, minimum = 1) {
    # Stay just inside the boundary when converting back from log(N).
    maximum <- max(1, limit$maximum * (1 - 16 * .Machine$double.eps))
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, NA_real_)
    }
    lower <- log(minimum)
    if (.getSampleSizePowerResidual(lower, designPlan, scenario, target) >= 0) {
        return(minimum)
    }
    upper <- log(min(max(2 * minimum, initialN), maximum))
    repeat {
        residual <- .getSampleSizePowerResidual(upper, designPlan, scenario, target)
        if (residual >= -1e-10) {
            break
        }
        if (upper >= log(maximum)) {
            .stopUnreachableSampleSizePower(designPlan, scenario, limit, target, target + residual)
        }
        lower <- upper
        upper <- min(upper + log(2), log(maximum))
    }
    root <- .getOneDimensionalRoot(.getSampleSizePowerResidual, 
        designPlan = designPlan, scenario = scenario, target = target,
        lower = lower, upper = upper, tolerance = 1e-10, 
        callingFunctionInformation = scenario$functionName)
    return(exp(root))
}

.getMinimumMeansTSampleSize <- function(designPlan) {
    rate <- .getLimitingMeansTAnalysis(designPlan)$rate
    # The residual degrees of freedom have an open lower bound.
    minimum <- designPlan$groups * (1 + 16 * .Machine$double.eps) / rate
    if (designPlan$groups == 2L) {
        ratio <- designPlan$allocationRatioPlanned
        minimum <- max(minimum, (1 + ratio) / rate, (1 + 1 / ratio) / rate)
        if (.usesWelchDegreesOfFreedom(designPlan)) {
            # Both group sizes must exceed one, also after the solver's log/exp round trip.
            return(minimum * (1 + 16 * .Machine$double.eps * max(1, log(minimum))))
        }
        counts <- .getNumberOfSubjectsTwoSample(minimum * rate, ratio)
        if (min(counts$n1, counts$n2) < 1) {
            minimum <- minimum * (1 + 16 * .Machine$double.eps)
        }
    }
    return(minimum)
}

.getSampleSizeFutilityScenario <- function(designPlan, alternative, initialN, parameter, functionName, maximum = Inf) {
    designPlan[[parameter]] <- alternative
    if (.isTrialDesignPlanMeans(designPlan) && !designPlan$normalApproximation) {
        minimum <- .getMinimumMeansTSampleSize(designPlan)
        scenario <- list(alternative = alternative, parameter = parameter, functionName = functionName)
        limit <- list(maximum = Inf)
        target <- 1 - designPlan$getBeta()
        if (any(.getMeansTDirectedEffects(designPlan) != 0)) {
            return(.getMeansTIntervalPlan(designPlan, scenario, minimum, target))
        }
        nMax <- .solveSampleSizeWithFutility(designPlan, scenario, initialN, limit, target, minimum)
        return(.getVerifiedSampleSizeFutilityResult(designPlan, scenario, nMax, NULL, limit, target, minimum))
    }
    rates <- designPlan$.design$informationRates
    .setSampleSizeFutilityInformation(designPlan, 1)
    unitBounds <- as.numeric(.getDirectedPlanFutilityBounds(designPlan))
    if (.isTrialDesignPlanRates(designPlan)) {
        scenario <- .getRatesPowerDrift(designPlan)
    } else if (.isTrialDesignPlanSurvival(designPlan)) {
        scenario <- list(slope = .getSurvivalPowerDrift(designPlan, .getDirectionUpper(designPlan)), correction = 0)
    } else {
        information <- as.numeric(getFisherInformation(designPlan, stage = designPlan$.design$kMax))
        scenario <- list(slope = abs(alternative - designPlan$thetaH0) * sqrt(information), correction = 0)
    }
    scenario$alternative <- alternative
    scenario$parameter <- parameter
    scenario$functionName <- functionName
    if (!is.finite(scenario$slope) || !is.finite(scenario$correction) || any(!is.finite(unitBounds))) {
        stopIllegalArgument("The planning alternative must yield finite standardized effects and bounds.",
            functionName = functionName, parameter = parameter, value = alternative,
            constraint = "finite standardized drift and futility limits",
            context = list(unitBounds = unitBounds), diagnosticId = "futility.sample_size_undefined_drift")
    }
    interimRates <- rates[-length(rates)]
    # Compare in the rejection direction; disabled stages already have the default negative boundary.
    drift <- scenario$slope * sqrt(interimRates)
    invalid <- which(unitBounds > drift + 8 * .Machine$double.eps * abs(drift))
    useMultistageSearch <- length(rates) %in% 3:10 &&
        (is.null(designPlan$.design$delayedInformation) || anyNA(designPlan$.design$delayedInformation))
    if (length(invalid) > 0L && length(rates) != 2L && !useMultistageSearch) {
        stopConflictingArguments("Futility exceeds the planning alternative ", alternative,
            " at stage ", invalid[1L], "; monotone sample size planning is required.",
            functionName = scenario$functionName, parameter = "futilityBounds", value = designPlan$.design$futilityBounds,
            relatedParameter = parameter, relatedValue = alternative,
            constraint = "each active directed futility effect at or below the planning effect",
            context = list(stages = invalid), diagnosticId = "futility.sample_size_nonmonotone")
    }

    target <- 1 - designPlan$getBeta()
    limit <- .getSampleSizeFutilityLimit(designPlan, unitBounds)
    if (maximum < limit$maximum) {
        limit$maximum <- maximum
        limit$enrollmentLimited <- TRUE
    }
    intervals <- NULL
    if (length(invalid) > 0L) {
        if (useMultistageSearch) {
            intervals <- .getMultistageTargetIntervals(designPlan, scenario, unitBounds, limit, target)
        } else {
            intervals <- .getTwoStageTargetIntervals(designPlan, scenario, unitBounds[1L], limit, target)
        }
        nMax <- intervals$lower[1L]
    } else {
        nMax <- .solveSampleSizeWithFutility(designPlan, scenario, initialN, limit, target)
    }
    return(.getVerifiedSampleSizeFutilityResult(designPlan, scenario, nMax, intervals, limit, target))
}

.getVerifiedSampleSizeFutilityResult <- function(designPlan, scenario, nMax, intervals, limit, target, minimum = 1) {
    if (is.finite(nMax)) {
        .setSampleSizeFutilityCandidate(designPlan, nMax, scenario$functionName)
        # Hold this scenario's final stopping rule fixed under H0, H01, and H1.
        theta <- .getSampleSizeFutilityDrift(designPlan, scenario, nMax, fractions = c(0, 0.5, 1))
        power <- getPowerAndAverageSampleNumber(designPlan$.design, theta = theta, nMax = nMax)
        achieved <- power$overallReject[3L]
        if (is.finite(achieved) && (abs(achieved - target) <= 1e-7 || (nMax == minimum && achieved >= target))) {
            return(list(nMax = nMax, intervals = intervals, maximum = limit$maximum, asn = power$averageSampleNumber, reject = power$rejectPerStage[, 3L],
                futility = power$futilityPerStage[, 3L], bounds = as.numeric(designPlan$futilityBoundsZValueScale)))
        }
    } else {
        achieved <- NA_real_
    }
    stopRuntimeIssue("Could not verify the sample size for alternative ", scenario$alternative, ".",
        functionName = scenario$functionName, parameter = scenario$parameter, value = scenario$alternative,
        constraint = "calculated power within tolerance of target power",
        context = list(maximumN = nMax, achievedPower = achieved, targetPower = target),
        diagnosticId = "futility.sample_size_power_verification")
}

.getSampleSizeFutilityScenarios <- function(designPlan, parameter, initialN, functionName, maximum = Inf) {
    candidate <- designPlan$clone(deep = TRUE)
    candidate$.design <- designPlan$.design$clone(deep = TRUE)
    scenarios <- Map(.getSampleSizeFutilityScenario, alternative = designPlan[[parameter]],
        initialN = initialN, maximum = maximum, 
        MoreArgs = list(designPlan = candidate, parameter = parameter, functionName = functionName))
    designPlan$futilityBoundsZValueScale <- do.call(cbind, lapply(scenarios, "[[", "bounds"))
    designPlan$futilityBoundsPValueScale <- stats::pnorm(-designPlan$futilityBoundsZValueScale)
    designPlan$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    designPlan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)

    if (any(vapply(scenarios, .hasSampleSizeTargetIntervals, logical(1L)))) {
        rows <- Map(.getScenarioTargetIntervals, scenarios, seq_along(scenarios), designPlan[[parameter]])
        designPlan$targetPowerIntervals <- do.call(rbind, rows)
        designPlan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
    }
    return(scenarios)
}

.getSampleSizeWithPlannedFutility <- function(designPlan, fixed) {
    if (.isTrialDesignPlanRates(designPlan)) {
        parameter <- "pi1"
        functionName <- "getSampleSizeRates"
    } else {
        parameter <- "alternative"
        functionName <- "getSampleSizeMeans"
    }
    scenarios <- .getSampleSizeFutilityScenarios(designPlan, parameter, fixed$nFixed, functionName)
    nMax <- vapply(scenarios, "[[", numeric(1L), "nMax")
    asn <- do.call(cbind, lapply(scenarios, "[[", "asn"))
    rates <- designPlan$.design$informationRates
    subjects <- outer(rates, nMax)
    result <- list(informationRates = matrix(rates, ncol = 1L), maxNumberOfSubjects = nMax,
        numberOfSubjects = subjects, expectedNumberOfSubjectsH0 = asn[1L, ],
        expectedNumberOfSubjectsH01 = asn[2L, ], expectedNumberOfSubjectsH1 = asn[3L, ],
        rejectPerStage = do.call(cbind, lapply(scenarios, "[[", "reject")),
        futilityPerStage = do.call(cbind, lapply(scenarios, "[[", "futility")))
    if (designPlan$groups == 2L) {
        result$numberOfSubjects1 <- .getNumberOfSubjects1(subjects, designPlan$allocationRatioPlanned)
        result$numberOfSubjects2 <- .getNumberOfSubjects2(subjects, designPlan$allocationRatioPlanned)
    }
    return(result)
}

.hasSampleSizeTargetIntervals <- function(scenario) {
    return(!is.null(scenario$intervals))
}

.getScenarioTargetIntervals <- function(scenario, index, alternative) {
    intervals <- scenario$intervals
    if (is.null(intervals)) {
        # Use the same interior rounding as the search so that feeding the
        # reported design limit back into a power plan remains admissible.
        upper <- max(scenario$nMax, scenario$maximum * (1 - 16 * .Machine$double.eps))
        intervals <- data.frame(lower = scenario$nMax, upper = upper,
            upperAtDesignLimit = is.finite(scenario$maximum))
    }
    return(data.frame(scenario = index, alternative = alternative, intervals))
}
