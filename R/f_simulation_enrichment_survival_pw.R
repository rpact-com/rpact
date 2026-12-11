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

#' @include f_simulation_enrichment.R
NULL

#'
#' @title
#' Get Simulation Enrichment Survival
#'
#' @description
#' Returns the simulated power, stopping and selection probabilities, conditional power,
#' and expected sample size for testing hazard ratios in an enrichment design testing situation.
#' The null hypothesis is defined by the hazard ratio \code{thetaH0}; values other
#' than 1 can be used, for example, to simulate non-inferiority designs.
#'
#' @inheritParams param_intersectionTest_Enrichment
#' @inheritParams param_typeOfSelection
#' @inheritParams param_effectMeasure
#' @inheritParams param_adaptations
#' @inheritParams param_threshold
#' @inheritParams param_effectList_enrichment_survival
#' @inheritParams param_successCriterion
#' @inheritParams param_design_with_default
#' @inheritParams param_thetaH0
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_kappa
#' @inheritParams param_eventTime
#' @inheritParams param_accrualTime
#' @inheritParams param_accrualIntensity
#' @inheritParams param_accrualIntensityType
#' @inheritParams param_dropoutRate1
#' @inheritParams param_dropoutRate2
#' @inheritParams param_dropoutTime
#' @inheritParams param_maxNumberOfSubjects_survival
#' @inheritParams param_minNumberOfEventsPerStage
#' @inheritParams param_maxNumberOfEventsPerStage
#' @inheritParams param_conditionalPowerSimulation
#' @inheritParams param_thetaH1
#' @inheritParams param_plannedEvents
#' @inheritParams param_maxNumberOfIterations
#' @inheritParams param_calcEventsFunction
#' @inheritParams param_selectPopulationsFunction
#' @inheritParams param_rValue
#' @inheritParams param_epsilonValue
#' @inheritParams param_seed
#' @inheritParams param_three_dots
#' @inheritParams param_showStatistics
#' @inheritParams param_maxNumberOfRawDatasetsPerStage
#' @inheritParams param_stratifiedAnalysis
#'
#' @details
#' At given design the function simulates the power, stopping probabilities,
#' selection probabilities, and expected event number at given number of events,
#' parameter configuration, and population selection rule in the enrichment situation.
#' An allocation ratio can be specified referring to the ratio of number of subjects
#' in the active treatment group as compared to the control group.
#'
#' The definition of \code{thetaH1} makes only sense if \code{kMax} > 1
#' and if \code{conditionalPower}, \code{minNumberOfEventsPerStage}, and
#' \code{maxNumberOfEventsPerStage} (or \code{calcEventsFunction}) are defined.
#'
#' \code{calcEventsFunction}\cr
#' This function returns the number of events at given conditional power
#' and conditional critical value for specified testing situation.
#' The function might depend on the variables
#' \code{stage},
#' \code{selectedPopulations},
#' \code{plannedEvents},
#' \code{directionUpper},
#' \code{thetaH0},
#' \code{allocationRatioPlanned},
#' \code{minNumberOfEventsPerStage},
#' \code{maxNumberOfEventsPerStage},
#' \code{conditionalPower},
#' \code{conditionalCriticalValue}, and
#' \code{overallEffects}.
#' The function has to contain the three-dots argument '...' (see examples).
#'
#' @template details_type_of_selection
#' @template details_observed_survival_dropout
#'
#' @template return_object_simulation_results
#' @template how_to_get_help_for_generics
#'
#' @template examples_get_simulation_enrichment_survival
#'
#' @keywords internal
#'
#' @noRd 
#' 
.getSimulationEnrichmentSurvivalPatientWise <- function(
        design = NULL,
        ...,
        thetaH0 = 1, # C_THETA_H0_SURVIVAL_DEFAULT
        effectList = NULL,
        kappa = 1,
        eventTime = 12,
        accrualTime = c(0, 12),
        accrualIntensity = 0.1,
        accrualIntensityType = c("auto", "absolute", "relative"),
        dropoutRate1 = 0,
        dropoutRate2 = 0,
        dropoutTime = 12,
        maxNumberOfSubjects = NA_real_,
        intersectionTest = c("Simes", "SpiessensDebois", "Bonferroni", "Sidak"),
        stratifiedAnalysis = TRUE,
        directionUpper = NA,
        adaptations = NA,
        typeOfSelection = c("best", "rBest", "epsilon", "all", "userDefined"),
        effectMeasure = c("effectEstimate", "testStatistic"),
        successCriterion = c("all", "atLeastOne"),
        epsilonValue = NA_real_,
        rValue = NA_real_,
        threshold = -Inf,
        plannedEvents = NA_real_,
        allocationRatioPlanned = NA_real_,
        minNumberOfEventsPerStage = NA_real_,
        maxNumberOfEventsPerStage = NA_real_,
        conditionalPower = NA_real_,
        thetaH1 = NA_real_,
        maxNumberOfIterations = NA_integer_,
        maxNumberOfRawDatasetsPerStage = 0,
        seed = NA_real_,
        calcEventsFunction = NULL,
        selectPopulationsFunction = NULL,
        showStatistics = FALSE,
        simulationTypeIsUserDefined = FALSE,
        piecewiseSurvivalTime = NULL) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "simulation", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSimulationEnrichmentSurvival",
            ignore = c(
                .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                    design,
                    powerCalculationEnabled = TRUE
                ),
                "showStatistics"
            ),
            ...
        )
    } else {
        .assertIsTrialDesignInverseNormalOrFisherOrFixed(design)
        .warnInCaseOfUnknownArguments(
            functionName = "getSimulationEnrichmentSurvival",
            ignore = "showStatistics",
            ...
        )
        .warnInCaseOfTwoSidedPowerArgument(...)
    }

    .assertIsOneSidedDesign(
        design,
        designType = "enrichment",
        engineType = "simulation"
    )
    .assertIsValidMaxNumberOfSubjects(
        maxNumberOfSubjects,
        naAllowed = TRUE
    )
    maxNumberOfRawDatasetsPerStage <- .assertIsValidMaxNumberOfRawDatasetsPerStage(
        maxNumberOfRawDatasetsPerStage)

    calcEventsFunctionIsUserDefined <- !is.null(calcEventsFunction)

    if (length(allocationRatioPlanned) != 1) {
        stopIllegalArgument(
            "'allocationRatioPlanned' (", .arrayToString(allocationRatioPlanned), ") ",
            "must have length 1",
            functionName = ".getSimulationEnrichmentSurvivalPatientWise",
            parameter = "allocationRatioPlanned",
            value = allocationRatioPlanned
        )
    }

    simulationResults <- .createSimulationResultsEnrichmentObject(
        design = design,
        effectList = effectList,
        eventTime = eventTime,
        kappa = kappa,
        accrualTime = accrualTime,
        accrualIntensity = accrualIntensity,
        dropoutRate1 = dropoutRate1,
        dropoutRate2 = dropoutRate2,
        dropoutTime = dropoutTime,
        intersectionTest = intersectionTest,
        stratifiedAnalysis = stratifiedAnalysis,
        directionUpper = directionUpper, # rates + survival only
        adaptations = adaptations,
        typeOfSelection = typeOfSelection,
        effectMeasure = effectMeasure,
        successCriterion = successCriterion,
        epsilonValue = epsilonValue,
        rValue = rValue,
        threshold = threshold,
        plannedEvents = plannedEvents, # survival only
        maxNumberOfSubjects = maxNumberOfSubjects,
        allocationRatioPlanned = allocationRatioPlanned,
        minNumberOfEventsPerStage = minNumberOfEventsPerStage, # survival only
        maxNumberOfEventsPerStage = maxNumberOfEventsPerStage, # survival only
        conditionalPower = conditionalPower,
        thetaH0 = thetaH0,
        thetaH1 = thetaH1, # means + survival only
        maxNumberOfIterations = maxNumberOfIterations,
        seed = seed,
        calcEventsFunction = calcEventsFunction, # survival only
        selectPopulationsFunction = selectPopulationsFunction,
        showStatistics = showStatistics,
        endpoint = "survival",
        simulationType = "patientWise",
        simulationTypeIsUserDefined = simulationTypeIsUserDefined,
        piecewiseSurvivalTime = piecewiseSurvivalTime
    )

    piecewiseSurvivalTime <- .alignPiecewiseSurvivalGroups(
        piecewiseSurvivalTime, simulationResults$effectList$subGroups)
    simulationResults$piecewiseSurvivalTime <- piecewiseSurvivalTime
    if (!is.null(piecewiseSurvivalTime)) {
        simulationResults$.setParameterType("piecewiseSurvivalTime", C_PARAM_USER_DEFINED)
        simulationResults$.piecewiseSurvivalArguments <- list(
            simulationType = "patientWise", maxNumberOfRawDatasetsPerStage = maxNumberOfRawDatasetsPerStage)
    }
    design <- simulationResults$.design
    effectList <- simulationResults$effectList
    successCriterion <- simulationResults$successCriterion
    effectMeasure <- simulationResults$effectMeasure
    adaptations <- simulationResults$adaptations
    gMax <- simulationResults$populations
    kMax <- simulationResults$.design$kMax
    intersectionTest <- simulationResults$intersectionTest
    typeOfSelection <- simulationResults$typeOfSelection
    thetaH0 <- simulationResults$thetaH0
    thetaH1 <- simulationResults$thetaH1 # means + survival only
    plannedEvents <- simulationResults$plannedEvents # survival only
    conditionalPower <- simulationResults$conditionalPower
    minNumberOfEventsPerStage <- simulationResults$minNumberOfEventsPerStage # survival only
    maxNumberOfEventsPerStage <- simulationResults$maxNumberOfEventsPerStage # survival only
    allocationRatioPlanned <- simulationResults$allocationRatioPlanned
    calcEventsFunction <- simulationResults$calcEventsFunction
    maxNumberOfIterations <- simulationResults$maxNumberOfIterations
    directionUpper <- simulationResults$directionUpper

    indices <- .getIndicesOfClosedHypothesesSystemForSimulation(gMax = gMax)

    cols <- nrow(effectList$hazardRatios)

    accrualSetup <- getAccrualTime(
        accrualTime = accrualTime,
        accrualIntensity = accrualIntensity,
        accrualIntensityType = accrualIntensityType,
        maxNumberOfSubjects = maxNumberOfSubjects
    )
    if (is.na(accrualSetup$maxNumberOfSubjects)) {
        if (identical(accrualIntensity, 1L)) {
            stopIllegalArgument("choose a 'accrualIntensity' > 1 or define 'maxNumberOfSubjects'",
                functionName = ".getSimulationEnrichmentSurvivalPatientWise",
                parameter = "accrualIntensity",
                relatedParameter = "maxNumberOfSubjects", value = accrualIntensity
            )
        }
        stopIllegalArgument("'maxNumberOfSubjects' must be defined",
            functionName = ".getSimulationEnrichmentSurvivalPatientWise",
            parameter = "maxNumberOfSubjects", value = maxNumberOfSubjects
        )
    }
    simulationResults$maxNumberOfSubjects <- accrualSetup$maxNumberOfSubjects
    simulationResults$.setParameterType(
        "maxNumberOfSubjects",
        accrualSetup$.getParameterType("maxNumberOfSubjects")
    )

    .setValueAndParameterType(simulationResults, "kappa", kappa, 1)

    allocationFraction <- .getFraction(allocationRatioPlanned)
    .warnInCaseOfExtremeAllocationRatios(allocationFraction[1], allocationFraction[2])

    accrualTime <- accrualSetup$.getAccrualTimeWithoutLeadingZero()
    recruitmentTimes <- .generateRecruitmentTimes(
        allocationRatioPlanned,
        accrualTime,
        accrualSetup$accrualIntensity
    )$recruit

    recruitmentTimes <- recruitmentTimes[1:accrualSetup$maxNumberOfSubjects]

    phi <- c(-log(1 - dropoutRate1), -log(1 - dropoutRate2)) / dropoutTime

    # to force last value to be last accrualTime
    recruitmentTimes[length(recruitmentTimes)] <- accrualTime[length(accrualTime)]

    if (.isTrialDesignFisher(design)) {
        weights <- .getWeightsFisher(design)
    } else if (.isTrialDesignFixed(design) || .isTrialDesignInverseNormal(design)) {
        weights <- .getWeightsInverseNormal(design)
    }

    # Perform the main simulation
    loopResult <- .performSimulationEnrichmentSurvivalLoopCpp(
        cols = cols,
        maxNumberOfIterations = maxNumberOfIterations,
        design = design,
        weights = weights,
        effectList = effectList,
        kappa = kappa,
        phi = phi,
        eventTime = eventTime,
        recruitmentTimes = recruitmentTimes,
        allocationFraction = allocationFraction,
        directionUpper = directionUpper,
        stratifiedAnalysis = stratifiedAnalysis,
        plannedEvents = plannedEvents,
        typeOfSelection = typeOfSelection,
        effectMeasure = effectMeasure,
        adaptations = adaptations,
        epsilonValue = epsilonValue,
        rValue = rValue,
        threshold = threshold,
        minNumberOfEventsPerStage = minNumberOfEventsPerStage,
        maxNumberOfEventsPerStage = maxNumberOfEventsPerStage,
        conditionalPower = conditionalPower,
        thetaH0 = thetaH0,
        thetaH1 = thetaH1,
        calcEventsFunction = calcEventsFunction,
        calcEventsFunctionIsUserDefined = calcEventsFunctionIsUserDefined,
        selectPopulationsFunction = selectPopulationsFunction,
        indices = indices,
        intersectionTest = intersectionTest,
        successCriterion = successCriterion,
        gMax = gMax,
        kMax = kMax,
        maxNumberOfRawDatasetsPerStage = maxNumberOfRawDatasetsPerStage,
        piecewiseSurvivalScenarios = .getPiecewiseSurvivalScenarios(piecewiseSurvivalTime)
    )

    # extract results from the simulation
    simulatedNumberEventsNotAchieved <- loopResult$simulatedNumberEventsNotAchieved
    simulatedAnalysisTime <- loopResult$simulatedAnalysisTime
    simulatedNumberOfSubjects <- loopResult$simulatedNumberOfSubjects
    simulatedSelections <- loopResult$simulatedSelections
    simulatedRejections <- loopResult$simulatedRejections
    simulatedNumberOfPopulations <- loopResult$simulatedNumberOfPopulations
    simulatedPopulationEventsPerStage <- loopResult$simulatedPopulationEventsPerStage
    simulatedSubsetEventsPerStage <- loopResult$simulatedSubsetEventsPerStage
    simulatedNumberOfEvents <- loopResult$simulatedNumberOfEvents
    simulatedSingleEventsPerStage <- loopResult$simulatedSingleEventsPerStage
    simulatedSuccessStopping <- loopResult$simulatedSuccessStopping
    simulatedFutilityStopping <- loopResult$simulatedFutilityStopping
    simulatedConditionalPower <- loopResult$simulatedConditionalPower
    simulatedRejectAtLeastOne <- loopResult$simulatedRejectAtLeastOne
    expectedNumberOfEvents <- loopResult$expectedNumberOfEvents
    expectedNumberOfSubjects <- loopResult$expectedNumberOfSubjects
    expectedStudyDuration <- loopResult$expectedStudyDuration
    iterations <- loopResult$iterations

    simulatedConditionalPower[1, ] <- NA_real_
    if (kMax > 1) {
        for (k in 2:kMax) {
            # Average over trials continuing from the preceding completed analysis.
            # (Missing-event counts also include trials that failed at earlier stages.)
            simulatedConditionalPower[k, ] <- simulatedConditionalPower[k, ] /
                (iterations[k - 1, ] - simulatedSuccessStopping[k - 1, ] -
                    simulatedFutilityStopping[k - 1, ])
        }
    }

    simulationResults$numberOfPopulations <- simulatedNumberOfPopulations / iterations
    simulationResults$numberOfSubjects <- simulatedNumberOfSubjects
    simulationResults$populationEventsPerStage <- simulatedPopulationEventsPerStage
    simulationResults$singleEventsPerSubsetAndStage <- simulatedSubsetEventsPerStage
    simulationResults$analysisTime <- simulatedAnalysisTime
    .setEventsNotAchieved(simulationResults, accrualSetup, 
        eventsNotAchieved = simulatedNumberEventsNotAchieved / maxNumberOfIterations)
    simulationResults$rejectAtLeastOne <- simulatedRejectAtLeastOne / maxNumberOfIterations
    simulationResults$selectedPopulations <- simulatedSelections / maxNumberOfIterations
    simulationResults$rejectedPopulationsPerStage <- simulatedRejections / maxNumberOfIterations
    simulationResults$successPerStage <- simulatedSuccessStopping / maxNumberOfIterations
    if (gMax == 1) {
        simulationResults$.setParameterType("successPerStage", C_PARAM_NOT_APPLICABLE)
    }
    simulationResults$futilityPerStage <- simulatedFutilityStopping / maxNumberOfIterations
    simulationResults$futilityStop <- base::colSums(simulatedFutilityStopping / maxNumberOfIterations)
    simulationResults$expectedNumberOfEvents <- expectedNumberOfEvents
    simulationResults$expectedNumberOfSubjects <- expectedNumberOfSubjects
    simulationResults$studyDuration <- expectedStudyDuration
    simulationResults$cumulativeEventsPerStage <- simulatedNumberOfEvents
    simulationResults$singleEventsPerStage <- simulatedSingleEventsPerStage
    simulationResults$iterations <- iterations
    if (kMax > 1) {
        simulationResults$earlyStop <- simulationResults$futilityPerStage +
            simulationResults$successPerStage[1:(kMax - 1), ]
        simulationResults$conditionalPowerAchieved <- simulatedConditionalPower
    }

    # set parameter types in simulationResults
    if (kMax > 1) {
        simulationResults$.setParameterType("expectedNumberOfSubjects", C_PARAM_GENERATED)
        simulationResults$.setParameterType("expectedNumberOfEvents", C_PARAM_GENERATED)
        simulationResults$.setParameterType("studyDuration", C_PARAM_GENERATED)
    }
    simulationResults$.setParameterType(
        "selectedPopulations",
        ifelse(gMax == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
    )

    simulationResults$.setParameterType("numberOfSubjects", C_PARAM_GENERATED)
    simulationResults$.setParameterType("analysisTime", C_PARAM_GENERATED)
    if (!all(is.na(simulationResults$conditionalPowerAchieved))) {
        simulationResults$.setParameterType("conditionalPowerAchieved", C_PARAM_GENERATED)
    }

    if (any(simulationResults$rejectedPopulationsPerStage < 0)) {
        stopRuntimeIssue("internal error, simulation not possible due to numerical overflow",
            functionName = ".getSimulationEnrichmentSurvivalPatientWise"
        )
    }
    
    .addStudyDurationToDesignPlan(simulationResults)

    simulationResults$.data <- loopResult$data
    simulationResults$.rawData <- .createSimulationSurvivalRawData(
        loopResult$rawData,
        enrichment = TRUE
    )
    
    .addObservedDropoutProportions(simulationResults, loopResult$dropoutRecords, cols, gMax)

    return(simulationResults)
}

#'
#' @title
#' Get Simulation Enrichment Survival
#'
#' @description
#' Returns the simulated power, stopping and selection probabilities, conditional power,
#' and expected sample size for testing hazard ratios in an enrichment design testing situation.
#'
#' Depending on \code{simulationType}, either a patient-wise survival simulation is performed
#' or normally distributed log-rank test statistics are simulated. The default
#' \code{simulationType = "auto"} chooses the simulation approach automatically based on
#' the explicitly specified arguments.
#' The null hypothesis is defined by the hazard ratio \code{thetaH0}; values other
#' than 1 can be used, for example, to simulate non-inferiority designs.
#'
#' @inheritParams param_intersectionTest_Enrichment
#' @inheritParams param_typeOfSelection
#' @inheritParams param_effectMeasure
#' @inheritParams param_adaptations
#' @inheritParams param_threshold
#' @inheritParams param_effectList_enrichment_survival
#' @inheritParams param_successCriterion
#' @inheritParams param_typeOfSelection
#' @inheritParams param_design_enrichment
#' @inheritParams param_thetaH0
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_kappa
#' @inheritParams param_eventTime
#' @inheritParams param_accrualTime
#' @inheritParams param_accrualIntensity
#' @inheritParams param_accrualIntensityType
#' @inheritParams param_dropoutRate1
#' @inheritParams param_dropoutRate2
#' @inheritParams param_dropoutTime
#' @inheritParams param_maxNumberOfSubjects_survival
#' @inheritParams param_minNumberOfEventsPerStage
#' @inheritParams param_maxNumberOfEventsPerStage
#' @inheritParams param_conditionalPowerSimulation
#' @inheritParams param_thetaH1
#' @inheritParams param_plannedEvents
#' @inheritParams param_maxNumberOfIterations
#' @inheritParams param_calcEventsFunction
#' @inheritParams param_selectPopulationsFunction
#' @inheritParams param_rValue
#' @inheritParams param_epsilonValue
#' @inheritParams param_seed
#' @inheritParams param_three_dots
#' @inheritParams param_showStatistics
#' @inheritParams param_stratifiedAnalysis
#' @inheritParams param_simulationType_enrichment_survival
#' @inheritParams param_maxNumberOfRawDatasetsPerStage
#'
#' @details
#' At given design the function simulates the power, stopping probabilities,
#' selection probabilities, and expected event number at given number of events,
#' parameter configuration, and population selection rule in the enrichment situation.
#' An allocation ratio can be specified referring to the ratio of number of subjects
#' in the active treatment group as compared to the control group.
#'
#' If \code{simulationType = "patientWise"}, patient-wise survival data are simulated based on
#' the specified accrual, event-time, and dropout assumptions. If
#' \code{simulationType = "testStatisticBased"}, normally distributed log-rank test statistics
#' are simulated instead. The default \code{simulationType = "auto"} selects the patient-wise
#' approach if patient-wise-specific arguments were explicitly specified; otherwise the
#' test-statistic-based approach is used for backward compatibility.
#' After a population selection, each subsequent patient-wise analysis targets
#' the planned increase in events among the selected subgroups. Events already
#' observed in those subgroups at the preceding analysis count toward the target.
#'
#' For inverse normal designs with fixed event targets, effect-scale futility limits
#' use the planned full-population event increments and treatment allocation.
#' A treatment-effect limit is a hazard ratio: the conversion uses the directed
#' log of the ratio of that limit to \code{thetaH0}. An effect-estimate limit
#' is already on the directed, null-centered log scale. Each interim Z boundary
#' is shared across scenarios and populations, including after selection.
#' With adaptive event targets, each path uses the stage event increments summed over
#' the disjoint retained subsets. Patient-wise simulations count observed events and
#' test-statistic-based simulations use modeled increments. The original inverse normal weights
#' combine stage information. Read the common Z boundary in \code{getData(simulation)$futilityBoundZValue}
#' at reached interim analyses. Disabled and final analyses report NA.
#' A custom \code{calcEventsFunction} can reassess events without specifying conditional power.
#' It returns the next cumulative event target in patient-wise simulations and the next
#' event increment in test-statistic-based simulations.
#'
#' For all simulation types, \code{populationEventsPerStage} reports stage-wise
#' event increments for populations still selected for analysis. Dropped populations
#' contribute zero to these means, which are averaged over iterations reaching the
#' stage. In contrast, \code{singleEventsPerSubsetAndStage} includes events in a
#' subset whenever it belongs to a selected population, even if its own population
#' hypothesis has been dropped.
#'
#' Printed drop-out observation times are reported once per population because
#' both treatment arms share the population's finishing analysis. The summary
#' groups both arm-specific proportions and one observation time under each
#' population. The arm-specific result fields remain available for extraction.
#'
#' For piecewise exponential event times, include a
#' \code{PiecewiseSurvivalTimeEnrichment} object in
#' \code{effectList$piecewiseSurvivalTime}. Its hazard ratios are represented
#' as a subgroup-by-interval-by-situation array; equivalently, they can be
#' supplied to the constructor as a named list of subgroup-by-interval matrices.
#' The situation dimension changes slowest, so printing the object displays one
#' subgroup-by-interval matrix for each situation.
#'
#' The definition of \code{thetaH1} makes only sense if \code{kMax} > 1
#' and if \code{conditionalPower}, \code{minNumberOfEventsPerStage}, and
#' \code{maxNumberOfEventsPerStage} (or \code{calcEventsFunction}) are defined.
#'
#' \code{calcEventsFunction}\cr
#' This function returns the number of events at given conditional power
#' and conditional critical value for specified testing situation.
#' The function might depend on the variables
#' \code{stage},
#' \code{selectedPopulations},
#' \code{plannedEvents},
#' \code{directionUpper},
#' \code{thetaH0},
#' \code{allocationRatioPlanned},
#' \code{minNumberOfEventsPerStage},
#' \code{maxNumberOfEventsPerStage},
#' \code{conditionalPower},
#' \code{conditionalCriticalValue}, and
#' \code{overallEffects}.
#' The function has to contain the three-dots argument '...' (see examples).
#'
#' @template details_type_of_selection
#' @template details_survival_conditional_power
#'
#' @template details_observed_survival_dropout
#'
#' @template return_object_simulation_results
#' @template how_to_get_help_for_generics
#'
#' @template examples_get_simulation_enrichment_survival
#'
#' @export
#'
getSimulationEnrichmentSurvival <- function(
        design = NULL,
        ...,
        thetaH0 = 1, # C_THETA_H0_SURVIVAL_DEFAULT
        simulationType = c("auto", "patientWise", "testStatisticBased", "patientWiseBasic"),
        effectList = NULL,
        kappa = 1,
        eventTime = 12, # C_EVENT_TIME_DEFAULT
        accrualTime = c(0, 12), # C_ACCRUAL_TIME_DEFAULT
        accrualIntensity = 0.1, # C_ACCRUAL_INTENSITY_DEFAULT
        accrualIntensityType = c("auto", "absolute", "relative"),
        dropoutRate1 = 0, # C_DROP_OUT_RATE_DEFAULT
        dropoutRate2 = 0, # C_DROP_OUT_RATE_DEFAULT
        dropoutTime = 12, # C_DROP_OUT_TIME_DEFAULT
        maxNumberOfSubjects = NA_real_,
        intersectionTest = c("Simes", "SpiessensDebois", "Bonferroni", "Sidak"), # C_INTERSECTION_TEST_ENRICHMENT_DEFAULT
        stratifiedAnalysis = TRUE, # C_STRATIFIED_ANALYSIS_DEFAULT
        directionUpper = NA, # C_DIRECTION_UPPER_SURVIVAL_DEFAULT
        adaptations = NA,
        typeOfSelection = c("best", "rBest", "epsilon", "all", "userDefined"), # C_TYPE_OF_SELECTION_DEFAULT
        effectMeasure = c("effectEstimate", "testStatistic"), # C_EFFECT_MEASURE_DEFAULT
        successCriterion = c("all", "atLeastOne"), # C_SUCCESS_CRITERION_DEFAULT
        epsilonValue = NA_real_,
        rValue = NA_real_,
        threshold = -Inf,
        plannedEvents = NA_real_,
        allocationRatioPlanned = NA_real_,
        minNumberOfEventsPerStage = NA_real_,
        maxNumberOfEventsPerStage = NA_real_,
        conditionalPower = NA_real_,
        thetaH1 = NA_real_,
        maxNumberOfIterations = NA_integer_, # C_MAX_SIMULATION_ITERATIONS_DEFAULT
        maxNumberOfRawDatasetsPerStage = 0,
        seed = NA_real_,
        calcEventsFunction = NULL,
        selectPopulationsFunction = NULL,
        showStatistics = FALSE) {
    piecewiseSurvivalTime <- if (is.list(effectList)) {
        effectList$piecewiseSurvivalTime
    } else {
        NULL
    }
    piecewiseEnabled <- inherits(piecewiseSurvivalTime, "PiecewiseSurvivalTimeEnrichment")
    if (!is.null(piecewiseSurvivalTime) && !piecewiseEnabled) {
        stopIllegalArgument("'effectList$piecewiseSurvivalTime' must be a PiecewiseSurvivalTimeEnrichment object",
            functionName = "getSimulationEnrichmentSurvival", parameter = "effectList$piecewiseSurvivalTime",
            value = piecewiseSurvivalTime, constraint = "PiecewiseSurvivalTimeEnrichment object",
            diagnosticId = "survival.piecewise_enrichment_class")
    }
    if (piecewiseEnabled) {
        piecewiseSurvivalTime$.validate(functionName = "getSimulationEnrichmentSurvival")
        if (!is.na(kappa) && kappa != 1) {
            stopIllegalArgument("'kappa' must be 1 for piecewise exponential survival times",
                functionName = "getSimulationEnrichmentSurvival", parameter = "kappa", value = kappa,
                constraint = "kappa = 1 for piecewise exponential survival",
                diagnosticId = "survival.piecewise_exponential_only")
        }
        conflicting <- intersect(names(effectList), c("piControls", "piTreatments", "hazardRatios"))
        if (length(conflicting) > 0) {
            stopConflictingArguments("piecewise survival cannot be combined with ",
                .arrayToString(paste0("effectList$", conflicting), encapsulate = TRUE),
                functionName = "getSimulationEnrichmentSurvival",
                parameter = paste0("effectList$", conflicting), value = effectList[conflicting],
                constraint = "ordinary and piecewise survival inputs are mutually exclusive",
                relatedParameter = "effectList$piecewiseSurvivalTime", relatedValue = piecewiseSurvivalTime,
                diagnosticId = "survival.piecewise_conflicting_effect_inputs")
        }
        if (!identical(as.character(effectList$subGroups),
                dimnames(piecewiseSurvivalTime$hazardRatio)[[1]])) {
            stopIllegalArgument("the subgroup names in 'effectList' and the piecewise specification must agree",
                functionName = "getSimulationEnrichmentSurvival", parameter = "effectList$subGroups",
                value = effectList$subGroups, constraint = "identical subgroup names in identical order",
                relatedParameter = "piecewiseSurvivalTime$groupNames",
                relatedValue = dimnames(piecewiseSurvivalTime$hazardRatio)[[1]],
                diagnosticId = "survival.piecewise_group_identity")
        }
        effectList$piecewiseSurvivalTime <- NULL
        effectList$hazardRatios <- .getPiecewiseInitialHazardRatios(piecewiseSurvivalTime)
        kappa <- 1
    }
    simulationType <- match.arg(simulationType)
    maxNumberOfRawDatasetsPerStage <- .assertIsValidMaxNumberOfRawDatasetsPerStage(
        maxNumberOfRawDatasetsPerStage)

    callArgs <- names(as.list(match.call(expand.dots = FALSE)))
    hasArg <- function(arg) {
        arg %in% callArgs
    }

    patientWiseOnlyArgs <- c(
        "kappa",
        "eventTime",
        "accrualTime",
        "accrualIntensity",
        "accrualIntensityType",
        "dropoutRate1",
        "dropoutRate2",
        "dropoutTime",
        "maxNumberOfSubjects"
    )

    usesPatientWiseOnlyArgs <- piecewiseEnabled || any(vapply(
        patientWiseOnlyArgs,
        hasArg,
        logical(1)
    )) || maxNumberOfRawDatasetsPerStage > 0

    simulationTypeIsUserDefined <- !identical(simulationType, "auto")

    if (simulationType == "auto") {
        if (usesPatientWiseOnlyArgs) {
            simulationType <- "patientWise"
        } else {
            simulationType <- "testStatisticBased"
        }
    }

    if (identical(simulationType, "testStatisticBased")) {
        if (maxNumberOfRawDatasetsPerStage > 0) {
            stopIllegalArgument(
                "raw data are only available for patient-wise simulations",
                functionName = "getSimulationEnrichmentSurvival",
                parameter = "maxNumberOfRawDatasetsPerStage",
                value = maxNumberOfRawDatasetsPerStage,
                relatedParameter = "simulationType",
                relatedValue = simulationType,
                diagnosticId = "simulation.raw_data_requires_patient_wise"
            )
        }
        if (usesPatientWiseOnlyArgs) {
            stopIllegalArgument("patient-wise simulation arguments cannot be specified if 'simulationType' = \"testStatisticBased\"",
                functionName = "getSimulationEnrichmentSurvival",
                parameter = "simulationType", value = simulationType,
                diagnosticId = "simulation.patient_inputs_with_statistic_engine"
            )
        }

        .rpactMessage(
            "Note: 'simulationType' = \"testStatisticBased\" simulates normally distributed ",
            "log-rank test statistics instead of patient-wise survival data. ",
            "To simulate patient-wise survival data, specify 'simulationType' = \"patientWise\" ",
            "and the corresponding arguments."
        )

        return(.getSimulationEnrichmentSurvivalBasic(
            design = design,
            thetaH0 = thetaH0,
            effectList = effectList,
            intersectionTest = intersectionTest,
            stratifiedAnalysis = stratifiedAnalysis,
            directionUpper = directionUpper,
            adaptations = adaptations,
            typeOfSelection = typeOfSelection,
            effectMeasure = effectMeasure,
            successCriterion = successCriterion,
            epsilonValue = epsilonValue,
            rValue = rValue,
            threshold = threshold,
            plannedEvents = plannedEvents,
            allocationRatioPlanned = allocationRatioPlanned,
            minNumberOfEventsPerStage = minNumberOfEventsPerStage,
            maxNumberOfEventsPerStage = maxNumberOfEventsPerStage,
            conditionalPower = conditionalPower,
            thetaH1 = thetaH1,
            maxNumberOfIterations = maxNumberOfIterations,
            seed = seed,
            calcEventsFunction = calcEventsFunction,
            selectPopulationsFunction = selectPopulationsFunction,
            showStatistics = showStatistics,
            simulationTypeIsUserDefined = simulationTypeIsUserDefined,
            ...
        ))
    }

    if (simulationType %in% c("patientWise", "patientWiseBasic")) {
        basicSimulationEnabled <- identical(simulationType, "patientWiseBasic")
        if (identical(simulationType, "patientWiseBasic")) {
            .rpactMessage(
                "Note: 'simulationType' = \"patientWiseBasic\" simulates patient-wise ",
                "survival data using R code instead of C++ code. ",
                "This approach is less efficient and should only be used for testing purposes. ",
                "To perform a more efficient patient-wise simulation, ",
                "specify 'simulationType' = \"patientWise\"."
            )
        }

        patientWiseFunction <- if (basicSimulationEnabled) {
            .getSimulationEnrichmentSurvivalPatientWiseBasic
        } else {
            .getSimulationEnrichmentSurvivalPatientWise
        }
        patientWiseArguments <- list(
            design = design,
            thetaH0 = thetaH0,
            effectList = effectList,
            kappa = kappa,
            eventTime = eventTime,
            accrualTime = accrualTime,
            accrualIntensity = accrualIntensity,
            accrualIntensityType = accrualIntensityType,
            dropoutRate1 = dropoutRate1,
            dropoutRate2 = dropoutRate2,
            dropoutTime = dropoutTime,
            maxNumberOfSubjects = maxNumberOfSubjects,
            intersectionTest = intersectionTest,
            stratifiedAnalysis = stratifiedAnalysis,
            directionUpper = directionUpper,
            adaptations = adaptations,
            typeOfSelection = typeOfSelection,
            effectMeasure = effectMeasure,
            successCriterion = successCriterion,
            epsilonValue = epsilonValue,
            rValue = rValue,
            threshold = threshold,
            plannedEvents = plannedEvents,
            allocationRatioPlanned = allocationRatioPlanned,
            minNumberOfEventsPerStage = minNumberOfEventsPerStage,
            maxNumberOfEventsPerStage = maxNumberOfEventsPerStage,
            conditionalPower = conditionalPower,
            thetaH1 = thetaH1,
            maxNumberOfIterations = maxNumberOfIterations,
            maxNumberOfRawDatasetsPerStage = maxNumberOfRawDatasetsPerStage,
            seed = seed,
            calcEventsFunction = calcEventsFunction,
            selectPopulationsFunction = selectPopulationsFunction,
            showStatistics = showStatistics
        )
        patientWiseArguments$piecewiseSurvivalTime <- piecewiseSurvivalTime
        if (!basicSimulationEnabled) {
            patientWiseArguments$simulationTypeIsUserDefined <- simulationTypeIsUserDefined
        }
        return(do.call(patientWiseFunction, c(patientWiseArguments, list(...))))
    }

    stopRuntimeIssue("unknown simulation type: ", dQuote(simulationType),
        functionName = "getSimulationEnrichmentSurvival",
        parameter = simulationType
    )
}
