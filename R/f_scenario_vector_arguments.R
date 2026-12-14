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

.scenarioVectorRegistry <- local({
    sequentialDesign <- list(
        scenario = character(),
        structural = c("informationRates", "futilityBounds", "userAlphaSpending", "userBetaSpending",
            "efficacyStops", "futilityStops"),
        other = c("...", "kMax", "alpha", "beta", "sided", "typeOfDesign", "deltaWT", "deltaPT1",
            "deltaPT0", "optimizationCriterion", "gammaA", "typeBetaSpending", "gammaB", "bindingFutility",
            "futilityBoundsScale", "directionUpper", "betaAdjustment", "constantBoundsHP",
            "twoSidedPower", "tolerance", "power")
    )
    means <- list(
        scenario = "alternative",
        structural = "stDev",
        other = c("design", "...", "groups", "normalApproximation", "meanRatio", "thetaH0",
            "directionUpper", "allocationRatioPlanned", "varianceMethod")
    )
    rates <- list(
        scenario = "pi1",
        structural = character(),
        other = c("design", "...", "groups", "riskRatio", "thetaH0", "pi2",
            "directionUpper", "allocationRatioPlanned", "normalApproximation")
    )
    survival <- list(
        scenario = c("pi1", "lambda1", "median1", "hazardRatio"),
        structural = c("lambda2", "piecewiseSurvivalTime", "accrualTime", "accrualIntensity"),
        other = c("design", "...", "typeOfComputation", "thetaH0", "directionUpper", "pi2", "median2",
            "kappa", "allocationRatioPlanned", "eventTime", "accrualIntensityType", "maxNumberOfSubjects",
            "dropoutRate1", "dropoutRate2", "dropoutTime")
    )
    counts <- list(
        scenario = c("lambda1", "theta"),
        structural = c("accrualTime", "accrualIntensity"),
        other = c("design", "...", "directionUpper", "lambda2", "lambda", "thetaH0", "overdispersion",
            "fixedExposureTime", "followUpTime", "maxNumberOfSubjects", "allocationRatioPlanned")
    )
    run <- c("design", "...", "maxNumberOfIterations", "seed", "showStatistics")
    subjects <- c("plannedSubjects", "minNumberOfSubjectsPerStage", "maxNumberOfSubjectsPerStage")
    events <- c("plannedEvents", "minNumberOfEventsPerStage", "maxNumberOfEventsPerStage")
    accrual <- c("accrualTime", "accrualIntensity")
    survivalSettings <- c("thetaH0", "directionUpper", "kappa", "eventTime", "accrualIntensityType",
        "dropoutRate1", "dropoutRate2", "dropoutTime", "maxNumberOfSubjects", "conditionalPower",
        "thetaH1", "maxNumberOfRawDatasetsPerStage", "calcEventsFunction")
    selection <- c("intersectionTest", "typeOfSelection", "effectMeasure", "successCriterion",
        "epsilonValue", "rValue", "threshold", "allocationRatioPlanned")
    shape <- c("activeArms", "typeOfShape", "gED50", "slope", "selectArmsFunction")
    subjectSettings <- c("conditionalPower", "calcSubjectsFunction")
    enrichment <- c("stratifiedAnalysis", "selectPopulationsFunction")
    list(
        getDesignCharacteristics = list(scenario = character(), structural = character(), other = c("design", "...")),
        getDesignConditionalDunnett = list(scenario = character(), structural = character(),
            other = c("alpha", "informationAtInterim", "...", "secondStageConditioning", "directionUpper")),
        getDesignFisher = list(scenario = character(),
            structural = c("userAlphaSpending", "alpha0Vec", "informationRates"),
            other = c("...", "kMax", "alpha", "method", "alpha0Scale", "sided", "bindingFutility",
                "directionUpper", "tolerance", "iterations", "seed")),
        getDesignFixed = list(scenario = character(), structural = character(),
            other = c("alpha", "...", "beta", "sided", "directionUpper", "twoSidedPower", "power")),
        getDesignGroupSequential = utils::modifyList(sequentialDesign,
            list(structural = c(sequentialDesign$structural, "delayedInformation"))),
        getDesignInverseNormal = utils::modifyList(sequentialDesign,
            list(other = c(sequentialDesign$other, "treatmentEffectConversion"))),
        getDesignSet = list(scenario = character(), structural = character(), other = "..."),
        getSampleSizeMeans = means,
        getPowerMeans = utils::modifyList(means, list(other = c(means$other, "maxNumberOfSubjects"))),
        getSimulationMeans = list(scenario = "alternative", structural = c("stDev", "stDevH1", subjects),
            other = c(run, subjectSettings, "groups", "normalApproximation", "meanRatio", "thetaH0",
                "directionUpper", "allocationRatioPlanned", "thetaH1", "varianceMethod")),
        getSimulationMultiArmMeans = list(scenario = "muMaxVector", containers = "effectMatrix",
            structural = c(subjects, "doseLevels", "stDev", "adaptations", "thetaH1", "stDevH1"),
            other = c(run, shape, selection, subjectSettings, "thetaH0")),
        getSampleSizeRates = utils::modifyList(rates, list(other = c(rates$other, "conservative"))),
        getPowerRates = utils::modifyList(rates, list(other = c(rates$other, "maxNumberOfSubjects"))),
        getSimulationRates = list(scenario = "pi1", structural = subjects,
            other = c(run, subjectSettings, "groups", "normalApproximation", "riskRatio", "thetaH0",
                "pi2", "directionUpper", "allocationRatioPlanned", "pi1H1", "pi2H1")),
        getSimulationMultiArmRates = list(scenario = "piMaxVector", containers = "effectMatrix",
            structural = c(subjects, "doseLevels", "adaptations", "piTreatmentsH1"),
            other = c(run, shape, selection, subjectSettings, "directionUpper", "piControl",
                "thetaH0", "piControlH1")),
        getSampleSizeSurvival = utils::modifyList(survival, list(other = c(survival$other,
            "followUpTime", "accountForObservationTimes"))),
        getPowerSurvival = utils::modifyList(survival, list(other = c(survival$other, "maxNumberOfEvents"))),
        getSimulationSurvival = list(scenario = survival$scenario,
            structural = c(survival$structural, events, "allocation1", "allocation2"),
            other = c(run, survivalSettings, "pi2", "median2", "longTimeSimulationAllowed")),
        getSimulationMultiArmSurvival = list(scenario = "omegaMaxVector",
            containers = c("effectMatrix", "piecewiseSurvivalTime"),
            structural = c(accrual, events, "doseLevels", "adaptations"),
            other = c(run, survivalSettings, shape, selection, "simulationType", "piControl", "correlationComputation")),
        getSampleSizeCounts = counts,
        getPowerCounts = counts,
        getSimulationCounts = list(scenario = counts$scenario,
            structural = c(accrual, "plannedCalendarTime"),
            other = c(run, setdiff(counts$other, c("design", "...")))),
        getSimulationEnrichmentMeans = list(scenario = character(), containers = "effectList",
            structural = c(subjects, "adaptations", "thetaH1", "stDevH1"),
            other = c(run, selection, subjectSettings, enrichment)),
        getSimulationEnrichmentRates = list(scenario = character(), containers = "effectList",
            structural = c(subjects, "adaptations", "piTreatmentH1"),
            other = c(run, selection, subjectSettings, enrichment, "directionUpper", "piControlH1")),
        getSimulationEnrichmentSurvival = list(scenario = character(), containers = "effectList",
            structural = c(accrual, events, "adaptations"),
            other = c(run, survivalSettings, selection, enrichment, "simulationType"))
    )
})

.scenarioVectorCapabilities <- function(constructor, inputs) {
    rule <- .scenarioVectorRegistry[[constructor]]
    piecewise <- inputs$piecewiseSurvivalTime
    if (constructor %in% c("getSampleSizeSurvival", "getPowerSurvival", "getSimulationSurvival") &&
            !is.null(piecewise) && (!is.atomic(piecewise) || any(!is.na(piecewise) & piecewise != 0))) {
        rule$structural <- c(rule$structural, "lambda1")
        rule$scenario <- intersect(rule$scenario, "hazardRatio")
    }
    if (startsWith(constructor, "getSimulationMultiArm") &&
            (identical(inputs$typeOfShape, "userDefined") || !is.null(inputs$effectMatrix) || !is.null(piecewise))) {
        rule$scenario <- character()
    }
    return(list(status = "supported", constructor = constructor, scenarioVectors = rule$scenario,
        structuralVectors = rule$structural, scenarioContainers = as.character(rule$containers),
        maxSimultaneousVectors = as.integer(length(rule$scenario) > 0L)))
}

#'
#' @title
#' Identify Scenario Vector Arguments
#'
#' @description
#' Identifies scenario and structural vector arguments for registered trial design,
#' planning, and simulation constructors.
#'
#' @param object A `ParameterSet` object.
#' @param overrides Named list of constructor inputs to consider in place of
#'   those in the object.
#'
#' @return A list with `status`, `constructor`, `scenarioVectors`,
#'   `structuralVectors`, `scenarioContainers`, and `maxSimultaneousVectors`. Objects without
#'   registered rules have status `"unsupported"`.
#'
#' @details
#' Scenario vectors describe alternative planning situations. Structural vectors
#' describe settings such as group standard deviations or accrual intervals.
#' For trial designs, structural vectors describe the analyses within one design,
#' for example through information rates or stage-specific stopping rules.
#' The registered trial design constructors have no scenario vector arguments.
#' Simulation scenario containers describe scenarios using matrices, lists, or
#' structured survival objects. They are reported separately from atomic vectors.
#' The registered planning functions are batched along one scenario argument
#' per call. The normal constructor validation applies to the actual values.
#'
#' @examples
#' getScenarioVectorArguments(getSampleSizeMeans())
#' getScenarioVectorArguments(getDesignGroupSequential(kMax = 2))
#'
#' @export
#'
getScenarioVectorArguments <- function(object, overrides = list()) {
    if (!inherits(object, "ParameterSet")) {
        stopIllegalArgument("Supply a ParameterSet object",
            functionName = "getScenarioVectorArguments", parameter = "object", value = object,
            constraint = "a ParameterSet object", diagnosticId = "comparison.scenario_object_invalid"
        )
    }
    if (!is.list(overrides) || is.data.frame(overrides) || (length(overrides) &&
            (is.null(names(overrides)) || anyNA(names(overrides)) ||
                any(!nzchar(names(overrides))) || anyDuplicated(names(overrides))))) {
        stopIllegalArgument("Supply overrides as a named list with unique argument names",
            functionName = "getScenarioVectorArguments", parameter = "overrides", value = overrides,
            constraint = "a named list with unique non-empty names", diagnosticId = "comparison.scenario_overrides_invalid"
        )
    }
    constructor <- NULL
    if (inherits(object, c("SimulationResults", "TrialDesign")) || .getClassName(object) %in% c(
            "TrialDesignPlanMeans", "TrialDesignPlanRates", "TrialDesignPlanSurvival", "TrialDesignPlanCountData")) {
        constructor <- .getGeneratorFunctionName(object)
    }
    if (is.null(constructor) || !constructor %in% names(.scenarioVectorRegistry)) {
        return(list(status = "unsupported", constructor = NULL, scenarioVectors = character(),
            structuralVectors = character(), scenarioContainers = character(), maxSimultaneousVectors = 0L))
    }
    generator <- get(constructor, envir = asNamespace("rpact"), inherits = FALSE)
    parameters <- .getComparisonPlanParameters(generator, constructor)
    unknown <- setdiff(names(overrides), parameters)
    if (length(unknown)) {
        stopArgumentUnknown("Unknown argument for ", constructor, ": ", unknown[1L],
            functionName = "getScenarioVectorArguments", parameter = unknown[1L], value = overrides[[unknown[1L]]],
            constraint = "a supported constructor argument", diagnosticId = "comparison.variation_argument_unknown",
            context = list(generator = constructor)
        )
    }
    inputs <- .getComparisonPlanInputs(object, parameters)
    inputs[names(overrides)] <- overrides
    return(.scenarioVectorCapabilities(constructor, inputs))
}

.scenarioVectorSide <- function(constructor, parameter, inputs) {
    survival <- constructor %in% c("getSampleSizeSurvival", "getPowerSurvival")
    null <- inputs$thetaH0
    if (is.null(null)) {
        null <- as.numeric(isTRUE(inputs$meanRatio) || isTRUE(inputs$riskRatio) ||
            survival || parameter %in% c("theta", "lambda1"))
    }
    if (survival && parameter != "hazardRatio" && !isTRUE(null == 1)) {
        return(NA_real_)
    }
    reference <- switch(parameter,
        alternative = null,
        pi1 = {
            if (survival) {
                inputs$pi2
            } else if (isTRUE(inputs$riskRatio)) {
                inputs$pi2 * null
            } else {
                inputs$pi2 + null
            }
        },
        hazardRatio = null,
        lambda1 = inputs$lambda2 * null,
        median1 = inputs$median2 / null,
        theta = null
    )
    value <- inputs[[parameter]]
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
            length(reference) != 1L || !is.finite(reference)) {
        return(NA_real_)
    }
    return(sign(value - reference))
}

.calculateScenarioVectorPlans <- function(generator, constructor, scenarios) {
    plans <- list()
    start <- 1L
    while (start <= length(scenarios)) {
        first <- scenarios[[start]]
        last <- start
        combined <- NULL
        if (start < length(scenarios)) {
            second <- scenarios[[start + 1L]]
            differing <- names(first)[!vapply(names(first), function(name) {
                return(identical(first[[name]], second[[name]]))
            }, logical(1))]
            candidates <- .scenarioVectorCapabilities(constructor, first)$scenarioVectors
            if (identical(names(first), names(second)) && length(differing) == 1L && differing %in% candidates) {
                fixed <- setdiff(names(first), differing)
                side <- .scenarioVectorSide(constructor, differing, first)
                while (!is.na(side) && last < length(scenarios)) {
                    nextInputs <- scenarios[[last + 1L]]
                    if (!identical(names(first), names(nextInputs)) ||
                            !identical(first[fixed], nextInputs[fixed]) ||
                            !identical(side, .scenarioVectorSide(constructor, differing, nextInputs))) {
                        break
                    }
                    last <- last + 1L
                }
                if (last > start) {
                    values <- vapply(scenarios[start:last], function(inputs) {
                        return(as.double(inputs[[differing]]))
                    }, numeric(1))
                    first[[differing]] <- values
                    # Preserve scalar-call behavior if the constructor rejects or reshapes the vector.
                    combined <- tryCatch(do.call(generator, first),
                        error = function(condition) {
                            return(NULL)
                        }, warning = function(condition) {
                            return(NULL)
                        })
                    if (!is.null(combined) &&
                            !isTRUE(all.equal(combined[[differing]], values, check.attributes = FALSE, tolerance = 0))) {
                        combined <- NULL
                    }
                }
            }
        }
        if (is.null(combined)) {
            scalarPlans <- lapply(scenarios[start:last], function(inputs) {
                return(do.call(generator, inputs))
            })
            plans <- c(plans, scalarPlans)
        } else {
            plans <- c(plans, list(combined))
        }
        start <- last + 1L
    }
    return(plans)
}
