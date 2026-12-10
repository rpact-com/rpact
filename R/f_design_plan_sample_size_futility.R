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

#' @include f_design_plan_means.R
NULL

.assertSampleSizeFutilitySupported <- function(plan, functionName) {
    if (.isTrialDesignPlanRates(plan) && !isTRUE(plan$normalApproximation)) {
        .assertExactRatesDesign(plan, functionName)
    }
    if (.isTrialDesignPlanMeans(plan) && !plan$normalApproximation) {
        .assertMeansTFutilityModel(plan)
        design <- plan$.design
        bounds <- .getMeansTDirectedEffects(plan)
        if (any(bounds != 0) && (!design$kMax %in% 2:10 ||
                (!is.null(design$delayedInformation) && !anyNA(design$delayedInformation)))) {
            stopConflictingArguments("Nonzero directed futility bounds require a plan without delayed information ",
                "and with two to ten analyses.",
                functionName = functionName, parameter = "futilityBounds", value = design$futilityBounds,
                relatedParameter = "normalApproximation", relatedValue = plan$normalApproximation,
                constraint = "two to ten analyses and no delayed information",
                context = list(groups = plan$groups, kMax = design$kMax, directedEffects = bounds),
                diagnosticId = "futility.means_t_positive_bounds_scope")
        }
    }
    if (plan$groups == 2L && plan$allocationRatioPlanned == 0) {
        stopConflictingArguments("Specify a positive allocation ratio for plan-dependent futility.",
            functionName = functionName, parameter = "allocationRatioPlanned", value = plan$allocationRatioPlanned,
            relatedParameter = "futilityBoundsScale", relatedValue = plan$.design$futilityBoundsScale,
            constraint = "fixed positive allocation ratio", diagnosticId = "futility.fixed_allocation_required")
    }
}

# All candidate evaluations use a private, single-alternative planning object.
.setSampleSizeFutilityInformation <- function(plan, nMax) {
    cumulative <- matrix(nMax * plan$.design$informationRates, ncol = 1L)
    if (.isTrialDesignPlanSurvival(plan)) {
        plan$cumulativeEventsPerStage <- cumulative
    } else {
        plan$maxNumberOfSubjects <- nMax
        plan$numberOfSubjects <- cumulative
    }
}

.setSampleSizeFutilityCandidate <- function(plan, nMax, functionName) {
    .setSampleSizeFutilityInformation(plan, nMax)
    .resolvePlanFutility(plan, functionName)
}

.getSampleSizeFutilityDrift <- function(plan, scenario, nMax, fractions = 1) {
    if (.isTrialDesignPlanMeans(plan) && !plan$normalApproximation) {
        alternatives <- plan$thetaH0 + fractions * (scenario$alternative - plan$thetaH0)
        return(.getMeansPowerDrift(plan, alternatives))
    }
    return(fractions * (scenario$slope + scenario$correction / sqrt(nMax)))
}

.getSampleSizePowerResidual <- function(logN, plan, scenario, target) {
    nMax <- exp(logN)
    if (.isTrialDesignPlanCountData(plan)) {
        power <- .getCountSampleSizePower(plan, nMax, scenario$slope, scenario$informationPerSubject)
        return(power$overallReject - target)
    }
    .setSampleSizeFutilityCandidate(plan, nMax, scenario$functionName)
    theta <- .getSampleSizeFutilityDrift(plan, scenario, nMax)
    result <- getPowerAndAverageSampleNumber(plan$.design, theta = theta, nMax = nMax)
    if (!is.finite(result$overallReject)) {
        stopRuntimeIssue("Power evaluation failed for alternative ", scenario$alternative, " at N = ", nMax, ".",
            functionName = scenario$functionName, parameter = scenario$parameter, value = scenario$alternative,
            constraint = "finite rejection probability",
            context = list(maximumN = nMax, targetPower = target), diagnosticId = "futility.sample_size_power_evaluation")
    }
    return(result$overallReject - target)
}

.getSampleSizeFutilityLimit <- function(plan, unitBounds) {
    # Under normal approximation each active Z boundary grows with sqrt(N).
    # Both the efficacy gap and the design's upper Z limit must be respected.
    critical <- .getCriticalValues(plan$.design, seq_along(unitBounds))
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

.stopUnreachableSampleSizePower <- function(plan, scenario, limit, target, power) {
    if (isTRUE(limit$enrollmentLimited)) {
        stopConflictingArguments("Target power ", target, " cannot be reached for hazard ratio ",
            scenario$alternative, " within the attainable number of events for the specified enrollment.",
            functionName = scenario$functionName, parameter = "maxNumberOfSubjects", value = plan$nFixed[1L],
            relatedParameter = scenario$parameter, relatedValue = scenario$alternative,
            constraint = "target power attainable within the enrollment-limited event count",
            context = list(maximumEvents = limit$maximum, targetPower = target, achievedPower = power),
            diagnosticId = "futility.sample_size_target_unreachable")
    }
    if (.isTrialDesignPlanRates(plan)) {
        design <- plan$.design
        rates <- paste0("'pi1' = ", scenario$alternative)
        if (plan$groups == 2L) {
            rates <- paste0(rates, ", 'pi2' = ", plan$pi2)
        }
        detail <- ""
        context <- list(futilityBoundsScale = design$futilityBoundsScale, targetPower = target,
            achievedPower = power, maximumN = limit$maximum, thetaH0 = plan$thetaH0)
        if (plan$groups == 2L) {
            context$pi2 <- plan$pi2
        }
        if (is.finite(limit$maximum)) {
            stage <- limit$stage
            context$stage <- stage
            context$inputBound <- design$futilityBounds[stage]
            sign <- ifelse(.getDirectionUpper(plan), 1, -1)
            context$futilityZ <- sign * limit$maximumZ
            context$efficacyZ <- sign * .getCriticalValues(design, stage)
            detail <- paste0(" Analysis ", stage, " limits the sample size: the input bound of ", context$inputBound,
                " corresponds to futility Z = ", signif(context$futilityZ, 6),
                " at the largest admissible sample size (efficacy Z = ", signif(context$efficacyZ, 6), ").")
        }
        stopConflictingArguments("'futilityBounds' (", paste(design$futilityBounds, collapse = ", "),
            ") on the '", design$futilityBoundsScale, "' scale: no admissible sample size attains the target power of ",
            100 * target, "% for ", rates, " and 'thetaH0' = ", plan$thetaH0,
            ".", detail, " Consider less stringent futility bounds.",
            functionName = scenario$functionName, parameter = "futilityBounds", value = design$futilityBounds,
            relatedParameter = scenario$parameter, relatedValue = scenario$alternative,
            constraint = "target power attainable in the admissible sample size range",
            context = context, diagnosticId = "futility.sample_size_target_unreachable")
    }
    stopConflictingArguments("Target power ", target, " cannot be reached for alternative ", scenario$alternative,
        " within the continuation region at stage ", limit$stage, ".",
        functionName = scenario$functionName, parameter = "futilityBounds", value = plan$.design$futilityBounds,
        relatedParameter = scenario$parameter, relatedValue = scenario$alternative,
        constraint = "target power attainable before a futility boundary reaches its upper limit",
        context = list(stage = limit$stage, maximumN = limit$maximum, targetPower = target, achievedPower = power),
        diagnosticId = "futility.sample_size_target_unreachable")
}

.solveSampleSizeWithFutility <- function(plan, scenario, initialN, limit, target, minimum = 1) {
    # Stay just inside the boundary when converting back from log(N).
    maximum <- max(1, limit$maximum * (1 - 16 * .Machine$double.eps))
    if (limit$maximum < 1) {
        .stopUnreachableSampleSizePower(plan, scenario, limit, target, NA_real_)
    }
    lower <- log(minimum)
    if (.getSampleSizePowerResidual(lower, plan, scenario, target) >= 0) {
        return(minimum)
    }
    upper <- log(min(max(2 * minimum, initialN), maximum))
    repeat {
        residual <- .getSampleSizePowerResidual(upper, plan, scenario, target)
        if (residual >= -1e-10) {
            break
        }
        if (upper >= log(maximum)) {
            .stopUnreachableSampleSizePower(plan, scenario, limit, target, target + residual)
        }
        lower <- upper
        upper <- min(upper + log(2), log(maximum))
    }
    root <- .getOneDimensionalRoot(.getSampleSizePowerResidual, plan = plan, scenario = scenario, target = target,
        lower = lower, upper = upper, tolerance = 1e-10, callingFunctionInformation = scenario$functionName)
    return(exp(root))
}

.getMinimumMeansTSampleSize <- function(plan) {
    rate <- .getLimitingMeansTAnalysis(plan)$rate
    # The residual degrees of freedom have an open lower bound.
    minimum <- plan$groups * (1 + 16 * .Machine$double.eps) / rate
    if (plan$groups == 2L) {
        ratio <- plan$allocationRatioPlanned
        minimum <- max(minimum, (1 + ratio) / rate, (1 + 1 / ratio) / rate)
        if (.usesWelchDegreesOfFreedom(plan)) {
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

.getSampleSizeFutilityScenario <- function(plan, alternative, initialN, parameter, functionName, maximum = Inf) {
    plan[[parameter]] <- alternative
    if (.isTrialDesignPlanMeans(plan) && !plan$normalApproximation) {
        minimum <- .getMinimumMeansTSampleSize(plan)
        scenario <- list(alternative = alternative, parameter = parameter, functionName = functionName)
        limit <- list(maximum = Inf)
        target <- 1 - plan$getBeta()
        if (any(.getMeansTDirectedEffects(plan) != 0)) {
            return(.getMeansTIntervalPlan(plan, scenario, minimum, target))
        }
        nMax <- .solveSampleSizeWithFutility(plan, scenario, initialN, limit, target, minimum)
        return(.getVerifiedSampleSizeFutilityResult(plan, scenario, nMax, NULL, limit, target, minimum))
    }
    rates <- plan$.design$informationRates
    .setSampleSizeFutilityInformation(plan, 1)
    unitBounds <- as.numeric(.getDirectedPlanFutilityBounds(plan))
    if (.isTrialDesignPlanRates(plan)) {
        scenario <- .getRatesPowerDrift(plan)
    } else if (.isTrialDesignPlanSurvival(plan)) {
        scenario <- list(slope = .getSurvivalPowerDrift(plan, .getDirectionUpper(plan)), correction = 0)
    } else {
        information <- as.numeric(getFisherInformation(plan, stage = plan$.design$kMax))
        scenario <- list(slope = abs(alternative - plan$thetaH0) * sqrt(information), correction = 0)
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
        (is.null(plan$.design$delayedInformation) || anyNA(plan$.design$delayedInformation))
    if (length(invalid) > 0L && length(rates) != 2L && !useMultistageSearch) {
        stopConflictingArguments("Futility exceeds the planning alternative ", alternative,
            " at stage ", invalid[1L], "; monotone sample size planning is required.",
            functionName = scenario$functionName, parameter = "futilityBounds", value = plan$.design$futilityBounds,
            relatedParameter = parameter, relatedValue = alternative,
            constraint = "each active directed futility effect at or below the planning effect",
            context = list(stages = invalid), diagnosticId = "futility.sample_size_nonmonotone")
    }

    target <- 1 - plan$getBeta()
    limit <- .getSampleSizeFutilityLimit(plan, unitBounds)
    if (maximum < limit$maximum) {
        limit$maximum <- maximum
        limit$enrollmentLimited <- TRUE
    }
    intervals <- NULL
    if (length(invalid) > 0L) {
        if (useMultistageSearch) {
            intervals <- .getMultistageTargetIntervals(plan, scenario, unitBounds, limit, target)
        } else {
            intervals <- .getTwoStageTargetIntervals(plan, scenario, unitBounds[1L], limit, target)
        }
        nMax <- intervals$lower[1L]
    } else {
        nMax <- .solveSampleSizeWithFutility(plan, scenario, initialN, limit, target)
    }
    return(.getVerifiedSampleSizeFutilityResult(plan, scenario, nMax, intervals, limit, target))
}

.getVerifiedSampleSizeFutilityResult <- function(plan, scenario, nMax, intervals, limit, target, minimum = 1) {
    if (is.finite(nMax)) {
        .setSampleSizeFutilityCandidate(plan, nMax, scenario$functionName)
        # Hold this scenario's final stopping rule fixed under H0, H01, and H1.
        theta <- .getSampleSizeFutilityDrift(plan, scenario, nMax, fractions = c(0, 0.5, 1))
        power <- getPowerAndAverageSampleNumber(plan$.design, theta = theta, nMax = nMax)
        achieved <- power$overallReject[3L]
        if (is.finite(achieved) && (abs(achieved - target) <= 1e-7 || (nMax == minimum && achieved >= target))) {
            return(list(nMax = nMax, intervals = intervals, maximum = limit$maximum, asn = power$averageSampleNumber, reject = power$rejectPerStage[, 3L],
                futility = power$futilityPerStage[, 3L], bounds = as.numeric(plan$futilityBoundsZValueScale)))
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

.getSampleSizeFutilityScenarios <- function(plan, parameter, initialN, functionName, maximum = Inf) {
    candidate <- plan$clone(deep = TRUE)
    candidate$.design <- plan$.design$clone(deep = TRUE)
    scenarios <- Map(.getSampleSizeFutilityScenario, alternative = plan[[parameter]],
        initialN = initialN, maximum = maximum, MoreArgs = list(plan = candidate, parameter = parameter, functionName = functionName))
    plan$futilityBoundsZValueScale <- do.call(cbind, lapply(scenarios, "[[", "bounds"))
    plan$futilityBoundsPValueScale <- stats::pnorm(-plan$futilityBoundsZValueScale)
    plan$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    plan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)

    if (any(vapply(scenarios, .hasSampleSizeTargetIntervals, logical(1L)))) {
        rows <- Map(.getScenarioTargetIntervals, scenarios, seq_along(scenarios), plan[[parameter]])
        plan$targetPowerIntervals <- do.call(rbind, rows)
        plan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
    }
    return(scenarios)
}

.getSampleSizeWithPlannedFutility <- function(plan, fixed) {
    if (.isTrialDesignPlanRates(plan)) {
        parameter <- "pi1"
        functionName <- "getSampleSizeRates"
    } else {
        parameter <- "alternative"
        functionName <- "getSampleSizeMeans"
    }
    scenarios <- .getSampleSizeFutilityScenarios(plan, parameter, fixed$nFixed, functionName)
    nMax <- vapply(scenarios, "[[", numeric(1L), "nMax")
    asn <- do.call(cbind, lapply(scenarios, "[[", "asn"))
    rates <- plan$.design$informationRates
    subjects <- outer(rates, nMax)
    result <- list(informationRates = matrix(rates, ncol = 1L), maxNumberOfSubjects = nMax,
        numberOfSubjects = subjects, expectedNumberOfSubjectsH0 = asn[1L, ],
        expectedNumberOfSubjectsH01 = asn[2L, ], expectedNumberOfSubjectsH1 = asn[3L, ],
        rejectPerStage = do.call(cbind, lapply(scenarios, "[[", "reject")),
        futilityPerStage = do.call(cbind, lapply(scenarios, "[[", "futility")))
    if (plan$groups == 2L) {
        result$numberOfSubjects1 <- .getNumberOfSubjects1(subjects, plan$allocationRatioPlanned)
        result$numberOfSubjects2 <- .getNumberOfSubjects2(subjects, plan$allocationRatioPlanned)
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
