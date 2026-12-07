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

#' @include f_simulation_enrichment.R
NULL

.getTreatmentsSubgroups <- function(maxNumberOfSubjects, allocationFraction, subGroups, prevalences) {
    allocatedTreatments <- rep(c(1, 2), allocationFraction)
    treatments <- rep(allocatedTreatments, length.out = maxNumberOfSubjects)
    subGroupVector <- sample(subGroups, size = maxNumberOfSubjects, replace = TRUE, prob = prevalences)
    list(treatments = treatments, subGroupVector = subGroupVector)
}

.sampleMultinomOne <- function(probabilities) {
    # Keep the workaround isolated so R's native sampler can replace it once
    # platform-independent rmultinom() is available in all supported R releases.
    .sampleMultinomOneCpp(probabilities)
}

updateSubGroupVector <- function(
        k,
        maxNumberOfSubjects,
        numberOfSubjects,
        subGroupVector,
        subGroups,
        prevSelected,
        allocationFraction) {
    subGroupVector <- subGroupVector[1:numberOfSubjects[k - 1]]

    while (length(subGroupVector) < maxNumberOfSubjects) {
        subGroup <- subGroups[.sampleMultinomOne(prevSelected)]
        subGroupVector <- c(
            subGroupVector,
            rep(subGroup, allocationFraction[1] + allocationFraction[2])
        )
    }
    subGroupVector[1:maxNumberOfSubjects]
}

.getPiecewiseEnrichmentSurvivalTimeRandom <- function(
        treatmentArm,
        subGroupIndex,
        piecewiseSurvivalTime,
        activeHazards,
        controlHazards) {
    hazards <- if (treatmentArm == 1) {
        activeHazards[subGroupIndex, ]
    } else {
        controlHazards[subGroupIndex, ]
    }
    # The piecewise specification is already validated; avoid constructing and
    # validating a PiecewiseSurvivalTime object for every patient.
    .getPiecewiseExponentialRandomNumbersFast(
        1,
        piecewiseSurvivalTime = piecewiseSurvivalTime$piecewiseSurvivalTime,
        piecewiseLambda = hazards
    )
}

#'
#' Calculates stage results for each simulation iteration step
#'
#' @noRd
#'
.getSimulatedStageResultsSurvivalEnrichmentPatientWise <- function(
        ...,
        design,
        weights,
        subGroups,
        prevalences,
        piControls,
        kappa,
        phi,
        eventTime,
        hazardRatios,
        piecewiseSurvivalTime = NULL,
        piecewiseActiveHazards = NULL,
        directionUpper,
        stratifiedAnalysis,
        plannedEvents,
        recruitmentTimes,
        allocationFraction,
        typeOfSelection,
        effectMeasure,
        adaptations,
        epsilonValue,
        rValue,
        threshold,
        minNumberOfEventsPerStage,
        maxNumberOfEventsPerStage,
        conditionalPower,
        thetaH0,
        thetaH1,
        calcEventsFunction,
        calcEventsFunctionIsUserDefined,
        selectPopulationsFunction,
        returnRawData = FALSE) {
    kMax <- length(plannedEvents)
    pMax <- length(hazardRatios)
    gMax <- log(length(hazardRatios), 2) + 1

    maxNumberOfSubjects <- length(recruitmentTimes)

    simLogRanks <- matrix(NA_real_, nrow = pMax, ncol = kMax)
    overallEventsPerStage <- numeric(kMax)
    populationEventsPerStage <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    subsetEventsPerStage <- matrix(0, nrow = pMax, ncol = kMax)
    overallEffects <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    testStatistics <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    logRankStatistics <- matrix(NA_real_, nrow = pMax, ncol = kMax)
    overallTestStatistics <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    separatePValues <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    conditionalCriticalValue <- rep(NA_real_, kMax - 1)
    conditionalPowerPerStage <- rep(NA_real_, kMax)
    selectedPopulations <- matrix(FALSE, nrow = gMax, ncol = kMax)
    selectedPopulations[, 1] <- TRUE
    selectedsubGroupsIndices <- matrix(FALSE, nrow = pMax, ncol = kMax)
    selectedsubGroupsIndices[, 1] <- TRUE
    adjustedPValues <- rep(NA_real_, kMax)
    populationHazardRatios <- rep(NA_real_, gMax)
    analysisTime <- rep(NA_real_, kMax)
    numberOfSubjects <- rep(NA_real_, kMax)
    eventsNotAchieved <- rep(FALSE, kMax)
    dropoutEnrolled <- dropoutDropped <- matrix(NA_real_, nrow = gMax * 2, ncol = kMax)

    ##  Create data set for first stage  ##
    treatmentsAndSubGroups <- .getTreatmentsSubgroups(maxNumberOfSubjects, allocationFraction, subGroups, prevalences)
    treatments <- treatmentsAndSubGroups$treatments
    subGroupVector <- treatmentsAndSubGroups$subGroupVector

    survivalDataSet <- data.frame(
        accrualTime = recruitmentTimes,
        subGroup = subGroupVector,
        treatmentArm = treatments
    )

    piecewiseEnabled <- inherits(piecewiseSurvivalTime, "PiecewiseSurvivalTimeEnrichment")
    if (piecewiseEnabled) {
        lambdaControl <- piecewiseSurvivalTime$lambdaControls
        lambdaActive <- piecewiseActiveHazards
    } else {
        lambdaControl <- getLambdaByPi(piControls, eventTime, kappa)
        lambdaActive <- hazardRatios^(1 / kappa) * lambdaControl
    }

    for (i in 1:maxNumberOfSubjects) {
        subGroupIndex <- which(survivalDataSet$subGroup[i] == subGroups)
        if (piecewiseEnabled) {
            survivalDataSet$survivalTime[i] <- .getPiecewiseEnrichmentSurvivalTimeRandom(
                survivalDataSet$treatmentArm[i], subGroupIndex,
                piecewiseSurvivalTime, lambdaActive, lambdaControl
            )
        } else if (survivalDataSet$treatmentArm[i] == 1) {
            survivalDataSet$survivalTime[i] <- (-log(1 - runif(1, 0, 1)))^(1 / kappa) /
                lambdaActive[subGroupIndex]
        } else {
            survivalDataSet$survivalTime[i] <- (-log(1 - runif(1, 0, 1)))^(1 / kappa) /
                lambdaControl[subGroupIndex]
        }
        survivalDataSet$dropoutTime[i] <- NA_real_
        if (any(phi > 0)) {
            if (phi[1] > 0) {
                if (survivalDataSet$treatmentArm[i] == 1) {
                    survivalDataSet$dropoutTime[i] <- -log(1 - runif(1, 0, 1)) / phi[1]
                }
            }
            if (phi[2] > 0) {
                if (survivalDataSet$treatmentArm[i] == 2) {
                    survivalDataSet$dropoutTime[i] <- -log(1 - runif(1, 0, 1)) / phi[2]
                }
            }
        } else {
            survivalDataSet$dropoutTime[i] <- NA_real_
        }
    }

    for (k in 1:kMax) {
        if (k == 1) {
            analysisTime[k] <- .findObservationTimeCpp(
                accrualTime = survivalDataSet$accrualTime,
                survivalTime = survivalDataSet$survivalTime,
                dropoutTime = survivalDataSet$dropoutTime,
                requiredStageEvents = plannedEvents[k]
            )
            if (is.na(analysisTime[k])) {
                eventsNotAchieved[k] <- TRUE
                break
            } else {
                numberOfSubjects[k] <- sum(survivalDataSet$accrualTime <= analysisTime[k])
                observedTime <- survivalDataSet$accrualTime + survivalDataSet$survivalTime
                eventObserved <- observedTime <= analysisTime[k] &
                    (is.na(survivalDataSet$dropoutTime) |
                        survivalDataSet$survivalTime <= survivalDataSet$dropoutTime)
                for (subset in seq_len(pMax)) {
                    if (selectedsubGroupsIndices[subset, k]) {
                        subsetEventsPerStage[subset, k] <- sum(eventObserved &
                            survivalDataSet$subGroup == subGroups[subset])
                    }
                }

                for (g in 1:gMax) {
                    if (selectedPopulations[g, k]) {
                        logRank <- .logRankTestEnrichmentCpp(
                            gMax = gMax,
                            survivalDataSet = survivalDataSet,
                            time = analysisTime[k],
                            subPopulation = g,
                            stratifiedAnalysis = stratifiedAnalysis,
                            directionUpper = directionUpper,
                            thetaH0 = thetaH0
                        )
                        testStatistics[g, k] <- logRank$logRank
                        overallTestStatistics[g, k] <- logRank$logRank
                        populationEventsPerStage[g, k] <- sum(logRank$events)
                    }
                }

                # Calculate overall number of events in this
                # stage.
                logRankOverall <- .logRankTestEnrichmentCpp(
                    gMax = 1,
                    survivalDataSet = survivalDataSet,
                    time = analysisTime[k],
                    subPopulation = 1,
                    stratifiedAnalysis = stratifiedAnalysis,
                    directionUpper = directionUpper,
                    thetaH0 = thetaH0
                )
                overallEventsPerStage[k] <- sum(logRankOverall$events)
            }
        } else {
            selectedsubGroupsIndices[, k] <- .createSelectedSubsets(selectedPopulations[, k])

            if (analysisTime[k - 1] < max(survivalDataSet$accrualTime)) {
                #  create new survival and dropout times for selected populations
                if (!all(selectedPopulations[, k] & selectedPopulations[, k - 1])) {
                    prevSelected <- prevalences
                    prevSelected[!selectedsubGroupsIndices[, k]] <- 0

                    subGroupVector <- updateSubGroupVector(
                        k,
                        maxNumberOfSubjects,
                        numberOfSubjects,
                        subGroupVector,
                        subGroups,
                        prevSelected,
                        allocationFraction
                    )

                    survivalDataSet$subGroup <- subGroupVector[1:maxNumberOfSubjects]

                    for (i in numberOfSubjects[k - 1]:maxNumberOfSubjects) {
                        subGroupIndex <- which(survivalDataSet$subGroup[i] == subGroups)
                        if (piecewiseEnabled) {
                            survivalDataSet$survivalTime[i] <- .getPiecewiseEnrichmentSurvivalTimeRandom(
                                survivalDataSet$treatmentArm[i], subGroupIndex,
                                piecewiseSurvivalTime, lambdaActive, lambdaControl
                            )
                        } else if (survivalDataSet$treatmentArm[i] == 1) {
                            survivalDataSet$survivalTime[i] <- (-log(1 - runif(1, 0, 1)))^(1 / kappa) /
                                lambdaActive[subGroupIndex]
                        } else {
                            survivalDataSet$survivalTime[i] <- (-log(1 - runif(1, 0, 1)))^(1 / kappa) /
                                lambdaControl[subGroupIndex]
                        }
                        survivalDataSet$dropoutTime[i] <- NA_real_
                        if (any(phi > 0)) {
                            if (phi[1] > 0) {
                                if (survivalDataSet$treatmentArm[i] == 1) {
                                    survivalDataSet$dropoutTime[i] <- -log(1 - runif(1, 0, 1)) / phi[1]
                                }
                            }
                            if (phi[2] > 0) {
                                if (survivalDataSet$treatmentArm[i] == 2) {
                                    survivalDataSet$dropoutTime[i] <- -log(1 - runif(1, 0, 1)) / phi[2]
                                }
                            }
                        } else {
                            survivalDataSet$dropoutTime[i] <- NA_real_
                        }
                    }
                }
            }

            selectedsubGroups <- .createSubGroupsCpp(gMax)[selectedsubGroupsIndices[, k]]

            survivalDatasetSelected <- survivalDataSet[survivalDataSet$subGroup %in% selectedsubGroups, ]
            previousSelectedEvents <- sum(
                survivalDatasetSelected$accrualTime + survivalDatasetSelected$survivalTime <=
                    analysisTime[k - 1] &
                    (is.na(survivalDatasetSelected$dropoutTime) |
                        survivalDatasetSelected$survivalTime <= survivalDatasetSelected$dropoutTime)
            )

            analysisTime[k] <- .findObservationTimeCpp(
                accrualTime = survivalDatasetSelected$accrualTime,
                survivalTime = survivalDatasetSelected$survivalTime,
                dropoutTime = survivalDatasetSelected$dropoutTime,
                requiredStageEvents = previousSelectedEvents +
                    plannedEvents[k] - plannedEvents[k - 1]
            )
            if (is.na(analysisTime[k])) {
                eventsNotAchieved[k] <- TRUE
                break
            } else {
                numberOfSubjects[k] <- sum(survivalDataSet$accrualTime <= analysisTime[k])
                observedTime <- survivalDataSet$accrualTime + survivalDataSet$survivalTime
                eventObserved <- observedTime > analysisTime[k - 1] &
                    observedTime <= analysisTime[k] &
                    (is.na(survivalDataSet$dropoutTime) |
                        survivalDataSet$survivalTime <= survivalDataSet$dropoutTime)
                for (subset in seq_len(pMax)) {
                    if (selectedsubGroupsIndices[subset, k]) {
                        subsetEventsPerStage[subset, k] <- sum(eventObserved &
                            survivalDataSet$subGroup == subGroups[subset])
                    }
                }
                for (g in 1:gMax) {
                    if (selectedPopulations[g, k]) {
                        logRank <- .logRankTestEnrichmentCpp(
                            gMax = gMax,
                            survivalDataSet = survivalDataSet,
                            time = analysisTime[k],
                            subPopulation = g,
                            stratifiedAnalysis = stratifiedAnalysis,
                            directionUpper = directionUpper,
                            thetaH0 = thetaH0
                        )
                        overallTestStatistics[g, k] <- logRank$logRank
                        populationEventsPerStage[g, k] <- sum(logRank$events)
                        if (populationEventsPerStage[g, k] - populationEventsPerStage[g, k - 1] > 0) {
                            testStatistics[g, k] <- (sqrt(populationEventsPerStage[g, k]) *
                                overallTestStatistics[g, k] -
                                sqrt(populationEventsPerStage[g, k - 1]) *
                                    overallTestStatistics[g, k - 1]) /
                                sqrt(populationEventsPerStage[g, k] - populationEventsPerStage[g, k - 1])
                        }
                    }
                }

                # Calculate overall number of events in this
                # stage.
                logRankOverall <- .logRankTestEnrichmentCpp(
                    gMax = 1,
                    survivalDataSet = survivalDatasetSelected,
                    time = analysisTime[k],
                    subPopulation = 1,
                    stratifiedAnalysis = stratifiedAnalysis,
                    directionUpper = directionUpper,
                    thetaH0 = thetaH0
                )
                overallEventsPerStage[k] <- sum(logRankOverall$events)
            }
            testStatistics[!selectedPopulations[, k], k] <- NA_real_
            overallEffects[!selectedPopulations[, k], k] <- NA_real_
            overallTestStatistics[!selectedPopulations[, k], k] <- NA_real_
        }

        for (g in seq_len(gMax)) {
            inPopulation <- survivalDataSet$subGroup %in% .createSubGroupsFromPopulationCpp(gMax, g)
            for (a in 1:2) {
                row <- (g - 1L) * 2L + a
                counts <- .captureDropoutCounts(survivalDataSet, analysisTime[k],
                    inPopulation & survivalDataSet$treatmentArm == a)
                dropoutEnrolled[row, k] <- counts[1]
                dropoutDropped[row, k] <- counts[2]
            }
        }

        separatePValues[, k] <- 1 - stats::pnorm(testStatistics[, k])

        overallEffects[, k] <- thetaH0 * exp(
            (2 * directionUpper - 1) *
                overallTestStatistics[, k] *
                (1 + allocationFraction[1] / allocationFraction[2]) /
                sqrt(allocationFraction[1] / allocationFraction[2]) /
                sqrt(populationEventsPerStage[, k])
        )

        allocationRatioPlanned <- allocationFraction[1] / allocationFraction[2]

        if (k < kMax) {
            # Bonferroni adjustment
            adjustedPValues[k] <- min(
                min(separatePValues[, k], na.rm = TRUE) * (colSums(selectedPopulations)[k]),
                1 - 1e-07
            )

            # conditional critical value to reject the null hypotheses at the next stage of the trial
            criticalValues <- .getCriticalValues(design)
            if (.isTrialDesignFisher(design)) {
                conditionalCriticalValue[k] <- .getOneMinusQNorm(min(
                    (criticalValues[k + 1] /
                        prod(adjustedPValues[1:k]^weights[1:k]))^(1 / weights[k + 1]),
                    1 - 1e-07
                ))
            } else {
                conditionalCriticalValue[k] <- (criticalValues[k + 1] *
                    sqrt(design$informationRates[k + 1]) -
                    .getOneMinusQNorm(adjustedPValues[1:k]) %*% weights[1:k]) /
                    sqrt(design$informationRates[k + 1] - design$informationRates[k])
            }

            if (adaptations[k]) {
                selectPopulationsFunctionArgs <- list(
                    effectVector = NULL,
                    stage = k,
                    directionUpper = directionUpper,
                    conditionalPower = conditionalPower,
                    conditionalCriticalValue = conditionalCriticalValue,
                    plannedEvents = plannedEvents,
                    allocationRatioPlanned = allocationRatioPlanned,
                    selectedPopulations = selectedPopulations,
                    thetaH0 = thetaH0,
                    thetaH1 = thetaH1,
                    overallEffects = overallEffects
                )

                args <- list(
                    typeOfSelection = typeOfSelection,
                    epsilonValue = epsilonValue,
                    rValue = rValue,
                    threshold = threshold,
                    selectPopulationsFunction = selectPopulationsFunction
                )

                if (effectMeasure == "testStatistic") {
                    selectPopulationsFunctionArgs$effectVector <- overallTestStatistics[, k]
                } else if (effectMeasure == "effectEstimate") {
                    if (is.na(directionUpper) || isTRUE(directionUpper)) {
                        selectPopulationsFunctionArgs$effectVector <- overallEffects[, k]
                    } else {
                        selectPopulationsFunctionArgs$effectVector <- 1 / overallEffects[, k]
                        args$threshold <- 1 / threshold
                    }
                }

                args$selectPopulationsFunctionArgs <- selectPopulationsFunctionArgs

                estimatedTheta <- thetaH1
                if (is.na(thetaH1)) {
                    estimatedTheta <- min(overallEffects[, k], na.rm = TRUE)
                }

                if (!directionUpper) {
                    estimatedTheta <- thetaH0^2 / estimatedTheta
                }

                conditionalCriticalValuePerStage <- conditionalCriticalValue
                if (calcEventsFunctionIsUserDefined) {
                    conditionalCriticalValuePerStage <- conditionalCriticalValue[k]
                }

                selectedPopulations[, k + 1] <- (selectedPopulations[, k] & do.call(.selectPopulations, args))

                # Stop if no population is selected for the next stage.
                if (colSums(selectedPopulations)[k + 1] == 0) {
                    break
                }

                estimatedThetaForCalc <- NA_real_
                if (calcEventsFunctionIsUserDefined) {
                    estimatedThetaForCalc <- estimatedTheta
                }

                newEvents <- calcEventsFunction(
                    stage = k + 1, # to be consistent with non-enrichment situation, cf. line 38
                    directionUpper = directionUpper,
                    conditionalPower = conditionalPower,
                    conditionalCriticalValue = conditionalCriticalValuePerStage,
                    plannedEvents = plannedEvents,
                    eventsOverStages = overallEventsPerStage,
                    # We need to pass one allocation ratio for each stage:
                    allocationRatioPlanned = rep(allocationRatioPlanned, length.out = k + 1),
                    selectedPopulations = selectedPopulations,
                    thetaH0 = thetaH0,
                    estimatedTheta = estimatedThetaForCalc,
                    overallEffects = overallEffects,
                    minNumberOfEventsPerStage = minNumberOfEventsPerStage,
                    maxNumberOfEventsPerStage = maxNumberOfEventsPerStage
                )

                if (is.null(newEvents) || length(newEvents) != 1 || !is.numeric(newEvents) || is.na(newEvents)) {
                    stopIllegalArgument(
                        "'calcEventsFunction' returned an illegal or undefined result (", newEvents, "); ",
                        "the output must be a single numeric value",
                        functionName = ".getSimulatedStageResultsSurvivalEnrichmentPatientWise",
                        parameter = "calcEventsFunction",
                        value = calcEventsFunction,
                        diagnosticId = "simulation.event_callback_result_invalid"
                    )
                }

                if (!is.na(conditionalPower) || calcEventsFunctionIsUserDefined) {
                    if (!calcEventsFunctionIsUserDefined) {
                        plannedEvents[(k + 1):kMax] <- plannedEvents[k] + cumsum(rep(ceiling(newEvents), kMax - k))
                    } else {
                        plannedEvents[k + 1] <- ceiling(newEvents)
                    }
                }
            } else {
                selectedPopulations[, k + 1] <- selectedPopulations[, k]
            }

            if (is.na(thetaH1)) {
                thetaStandardized <- log(.applyDirectionOfAlternative(
                    overallEffects[selectedPopulations[1:gMax, k], k],
                    directionUpper,
                    type = "minMax",
                    phase = "planning"
                ) / thetaH0)
            } else {
                thetaStandardized <- log(thetaH1 / thetaH0)
            }
            thetaStandardized <- (2 * directionUpper - 1) * thetaStandardized

            conditionalPowerPerStage[k] <- 1 -
                stats::pnorm(
                    conditionalCriticalValue[k] -
                        thetaStandardized *
                            sqrt(plannedEvents[k + 1] - plannedEvents[k]) *
                            sqrt(allocationFraction[1] / allocationFraction[2]) /
                            (1 + allocationFraction[1] / allocationFraction[2])
                )
        }
    }

    result <- list(
        dropoutEnrolled = dropoutEnrolled,
        dropoutDropped = dropoutDropped,
        eventsNotAchieved = eventsNotAchieved,
        populationEventsPerStage = populationEventsPerStage,
        subsetEventsPerStage = subsetEventsPerStage,
        plannedEvents = plannedEvents,
        analysisTime = analysisTime,
        numberOfSubjects = numberOfSubjects,
        testStatistics = testStatistics,
        overallEffects = overallEffects,
        overallTestStatistics = overallTestStatistics,
        separatePValues = separatePValues,
        conditionalCriticalValue = conditionalCriticalValue,
        conditionalPowerPerStage = conditionalPowerPerStage,
        selectedPopulations = selectedPopulations
    )
    if (isTRUE(returnRawData)) {
        result$rawData <- survivalDataSet
    }
    return(result)
}

#'
#' Get Simulation Enrichment Survival (R Based)
#'
#' @noRd
#'
.getSimulationEnrichmentSurvivalPatientWiseBasic <- function(
        design = NULL,
        ...,
        thetaH0 = 1, # C_THETA_H0_SURVIVAL_DEFAULT
        effectList = NULL,
        piecewiseSurvivalTime = NULL,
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
        maxNumberOfRawDatasetsPerStage
    )

    calcEventsFunctionIsUserDefined <- !is.null(calcEventsFunction)

    if (length(allocationRatioPlanned) != 1) {
        stopIllegalArgument(
            "'allocationRatioPlanned' (", .arrayToString(allocationRatioPlanned), ") ",
            "must have length 1",
            functionName = ".getSimulationEnrichmentSurvivalPatientWiseBasic",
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
        simulationType = "patientWiseBasic",
        piecewiseSurvivalTime = piecewiseSurvivalTime
    )
    piecewiseSurvivalTime <- .alignPiecewiseSurvivalGroups(
        piecewiseSurvivalTime, simulationResults$effectList$subGroups)
    simulationResults$piecewiseSurvivalTime <- piecewiseSurvivalTime
    if (!is.null(piecewiseSurvivalTime)) {
        simulationResults$.setParameterType("piecewiseSurvivalTime", C_PARAM_USER_DEFINED)
        simulationResults$.piecewiseSurvivalArguments <- list(
            simulationType = "patientWiseBasic", maxNumberOfRawDatasetsPerStage = maxNumberOfRawDatasetsPerStage)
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
    populationSubsetIndices <- lapply(seq_len(gMax), function(g) {
        which(effectList$subGroups %in% .createSubGroupsFromPopulationCpp(gMax, g))
    })

    simulatedNumberEventsNotAchieved <- matrix(0, nrow = kMax, ncol = cols)
    simulatedAnalysisTime <- matrix(0, nrow = kMax, ncol = cols)
    simulatedNumberOfSubjects <- matrix(0, nrow = kMax, ncol = cols)
    simulatedSelections <- array(0, dim = c(kMax, cols, gMax))
    simulatedRejections <- array(0, dim = c(kMax, cols, gMax))
    simulatedNumberOfPopulations <- matrix(0, nrow = kMax, ncol = cols)
    simulatedPopulationEventsPerStage <- array(0, dim = c(kMax, cols, gMax))
    simulatedSubsetEventsPerStage <- array(0, dim = c(kMax, cols, 2^(gMax - 1)))
    simulatedNumberOfEvents <- matrix(0, nrow = kMax, ncol = cols)
    simulatedSingleEventsPerStage <- matrix(0, nrow = kMax, ncol = cols)
    simulatedSuccessStopping <- matrix(0, nrow = kMax, ncol = cols)
    simulatedFutilityStopping <- matrix(0, nrow = kMax - 1, ncol = cols)
    simulatedConditionalPower <- matrix(0, nrow = kMax, ncol = cols)
    simulatedRejectAtLeastOne <- rep(0, cols)
    expectedNumberOfEvents <- rep(0, cols)
    expectedNumberOfSubjects <- rep(0, cols)
    expectedStudyDuration <- rep(0, cols)
    iterations <- matrix(0, nrow = kMax, ncol = cols)
    rawDataPerStage <- matrix(0L, nrow = cols, ncol = kMax)
    rawDataSets <- list()
    dropoutRecords <- matrix(NA_real_, nrow = cols * maxNumberOfIterations * (gMax * 2) * kMax, ncol = 8)

    len <- maxNumberOfIterations * kMax * gMax * cols

    dataIterationNumber <- rep(NA_real_, len)
    dataStageNumber <- rep(NA_real_, len)
    dataArmNumber <- rep(NA_real_, len)
    dataAlternative <- rep(NA_real_, len)
    dataEffect <- rep(NA_real_, len)
    dataAnalysisTime <- rep(NA_real_, len)
    dataNumberOfSubjects <- rep(NA_real_, len)
    dataNumberOfEvents <- rep(NA_real_, len)
    dataRejectPerStage <- rep(NA, len)
    dataFutilityStop <- rep(NA_real_, len)
    dataSuccessStop <- rep(NA, len)
    dataFutilityStop <- rep(NA, len)
    dataTestStatistics <- rep(NA_real_, len)
    dataConditionalCriticalValue <- rep(NA_real_, len)
    dataConditionalPowerAchieved <- rep(NA_real_, len)
    dataEffectEstimate <- rep(NA_real_, len)
    dataPValuesSeparate <- rep(NA_real_, len)

    accrualSetup <- getAccrualTime(
        accrualTime = accrualTime,
        accrualIntensity = accrualIntensity,
        accrualIntensityType = accrualIntensityType,
        maxNumberOfSubjects = maxNumberOfSubjects
    )
    if (is.na(accrualSetup$maxNumberOfSubjects)) {
        if (identical(accrualIntensity, 1L)) {
            stopIllegalArgument("choose a 'accrualIntensity' > 1 or define 'maxNumberOfSubjects'",
                functionName = ".getSimulationEnrichmentSurvivalPatientWiseBasic",
                parameter = "accrualIntensity",
                relatedParameter = "maxNumberOfSubjects", value = accrualIntensity
            )
        }
        stopIllegalArgument("'maxNumberOfSubjects' must be defined",
            functionName = ".getSimulationEnrichmentSurvivalPatientWiseBasic",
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
    } else {
        stopRuntimeIssue("unsuported trial design for simulation enrichment: ", .getClassName(design),
            functionName = ".getSimulationEnrichmentSurvivalPatientWiseBasic",
            parameter = "design", value = design
        )
    }

    index <- 1
    allPiecewiseActiveHazards <- if (inherits(
            piecewiseSurvivalTime, "PiecewiseSurvivalTimeEnrichment")) {
        piecewiseSurvivalTime$getActiveHazards()
    } else {
        NULL
    }
    pathEffects <- .getSurvivalIntersectionPathEffects(design, thetaH0, directionUpper,
        !is.na(conditionalPower) || calcEventsFunctionIsUserDefined)
    pathZ <- NULL
    if (!is.null(pathEffects)) {
        dataFutilityBoundZValue <- rep(NA_real_, len)
    }
    for (i in seq_len(cols)) {
        piecewiseActiveHazards <- if (!is.null(allPiecewiseActiveHazards)) {
            matrix(
                allPiecewiseActiveHazards[, , i, drop = FALSE],
                nrow = length(effectList$subGroups),
                dimnames = dimnames(piecewiseSurvivalTime$hazardRatio)[1:2]
            )
        } else {
            NULL
        }
        for (j in seq_len(maxNumberOfIterations)) {
            returnRawData <- maxNumberOfRawDatasetsPerStage > 0 &&
                any(rawDataPerStage[i, ] < maxNumberOfRawDatasetsPerStage)
            stageResults <- .getSimulatedStageResultsSurvivalEnrichmentPatientWise(
                design = design,
                weights = weights,
                subGroups = effectList$subGroups,
                prevalences = effectList$prevalences,
                piControls = effectList$piControls,
                hazardRatios = effectList$hazardRatios[i, ],
                piecewiseSurvivalTime = piecewiseSurvivalTime,
                piecewiseActiveHazards = piecewiseActiveHazards,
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
                returnRawData = returnRawData
            )

            if (!is.null(pathEffects)) {
                pathZ <- .getEnrichmentSurvivalPathBounds(stageResults, pathEffects,
                    design$informationRates, allocationFraction[1] / allocationFraction[2])
            }
            closedTest <- .performClosedCombinationTestForSimulationEnrichment(
                stageResults = stageResults,
                design = design,
                indices = indices,
                intersectionTest = intersectionTest,
                successCriterion = successCriterion, pathZ = pathZ
            )

            recordRows <- ((i - 1L) * maxNumberOfIterations + j - 1L) * (gMax * 2) * kMax + seq_len((gMax * 2) * kMax)
            dropoutRecords[recordRows, ] <- .finishDropoutRecords(stageResults, closedTest, i, j,
                groups = gMax, arms = 2, sharedControl = FALSE)

            stopStage <- NA_integer_
            for (k in seq_len(kMax)) {
                stoppedEarly <- k < kMax && (
                    isTRUE(closedTest$successStop[k]) || isTRUE(closedTest$futilityStop[k])
                )
                if (!stageResults$eventsNotAchieved[k] && (stoppedEarly || k == kMax)) {
                    stopStage <- k
                    break
                }
            }
            if (!is.na(stopStage) && returnRawData &&
                    rawDataPerStage[i, stopStage] < maxNumberOfRawDatasetsPerStage) {
                rawDataSets[[length(rawDataSets) + 1L]] <- list(
                    data = stageResults$rawData,
                    scenario = i,
                    iterationNumber = j,
                    stopStage = stopStage,
                    analysisTime = stageResults$analysisTime[stopStage]
                )
                rawDataPerStage[i, stopStage] <- rawDataPerStage[i, stopStage] + 1L
            }

            if (!is.null(pathZ)) {
                .assertSurvivalIntersectionPathBounds(pathZ, pathEffects, design, stageResults, closedTest, i, j)
            }
            rejectAtSomeStage <- FALSE
            rejectedPopulationsBefore <- rep(FALSE, gMax)

            for (k in 1:kMax) {
                if (stageResults$eventsNotAchieved[k]) {
                    # No later analysis is available, but earlier rejections remain valid.
                    for (futureK in k:kMax) {
                        simulatedNumberEventsNotAchieved[futureK, i] <-
                            simulatedNumberEventsNotAchieved[futureK, i] + 1
                        simulatedRejections[futureK, i, ] <-
                            simulatedRejections[futureK, i, ] + rejectedPopulationsBefore
                    }
                    break
                } else {
                    simulatedAnalysisTime[k, i] <- simulatedAnalysisTime[k, i] + stageResults$analysisTime[k]
                    simulatedNumberOfSubjects[k, i] <- simulatedNumberOfSubjects[k, i] +
                        stageResults$numberOfSubjects[k]

                    simulatedRejections[k, i, ] <- simulatedRejections[k, i, ] +
                        (closedTest$rejected[, k] &
                            closedTest$selectedPopulations[1:gMax, k] |
                            rejectedPopulationsBefore)

                    simulatedSelections[k, i, ] <- simulatedSelections[k, i, ] + closedTest$selectedPopulations[, k]

                    for (g in 1:gMax) {
                        if (!is.na(stageResults$populationEventsPerStage[g, k])) {
                            simulatedPopulationEventsPerStage[k, i, g] <- simulatedPopulationEventsPerStage[k, i, g] +
                                sum(stageResults$subsetEventsPerStage[populationSubsetIndices[[g]], k])
                        }
                    }
                    simulatedSubsetEventsPerStage[k, i, ] <-
                        simulatedSubsetEventsPerStage[k, i, ] +
                        stageResults$subsetEventsPerStage[, k]
                    simulatedNumberOfPopulations[k, i] <- simulatedNumberOfPopulations[k, i] +
                        sum(closedTest$selectedPopulations[, k])

                    if (!any(is.na(closedTest$successStop))) {
                        simulatedSuccessStopping[k, i] <- simulatedSuccessStopping[k, i] + closedTest$successStop[k]
                    }

                    if ((kMax > 1) && (k < kMax)) {
                        if (!any(is.na(closedTest$futilityStop))) {
                            simulatedFutilityStopping[k, i] <- simulatedFutilityStopping[k, i] +
                                (closedTest$futilityStop[k] && !closedTest$successStop[k])
                        }
                        if (!closedTest$successStop[k] && !closedTest$futilityStop[k]) {
                            simulatedConditionalPower[k + 1, i] <- simulatedConditionalPower[k + 1, i] +
                                stageResults$conditionalPowerPerStage[k]
                        }
                    }

                    iterations[k, i] <- iterations[k, i] + 1

                    simulatedNumberOfEvents[k, i] <- simulatedNumberOfEvents[k, i] +
                        stageResults$plannedEvents[k]
                    simulatedSingleEventsPerStage[k, i] <-
                        simulatedSingleEventsPerStage[k, i] +
                        if (k == 1) stageResults$plannedEvents[k] else
                            stageResults$plannedEvents[k] - stageResults$plannedEvents[k - 1]

                    for (g in 1:gMax) {
                        dataIterationNumber[index] <- j
                        dataStageNumber[index] <- k
                        dataArmNumber[index] <- g
                        dataAlternative[index] <- i
                        dataEffect[index] <- effectList$hazardRatios[i, g]
                        dataAnalysisTime[index] <- stageResults$analysisTime[k]
                        dataNumberOfSubjects[index] <- stageResults$numberOfSubjects[k]
                        dataNumberOfEvents[index] <- round(stageResults$populationEventsPerStage[g, k], 1)
                        dataRejectPerStage[index] <- closedTest$rejected[g, k]
                        dataTestStatistics[index] <- stageResults$testStatistics[g, k]
                        dataSuccessStop[index] <- closedTest$successStop[k]
                        if (k < kMax) {
                            if (!is.null(pathZ)) {
                                dataFutilityBoundZValue[index] <- pathZ[k]
                            }
                            dataFutilityStop[index] <- closedTest$futilityStop[k]
                            dataConditionalCriticalValue[index] <- stageResults$conditionalCriticalValue[k]
                            dataConditionalPowerAchieved[index + 1] <- stageResults$conditionalPowerPerStage[k]
                        }
                        dataEffectEstimate[index] <- stageResults$overallEffects[g, k]
                        dataPValuesSeparate[index] <- closedTest$separatePValues[g, k]
                        index <- index + 1
                    }

                    if (
                        !rejectAtSomeStage &&
                            any(
                                closedTest$rejected[, k] &
                                    closedTest$selectedPopulations[1:gMax, k] |
                                    rejectedPopulationsBefore
                            )
                        ) {
                        simulatedRejectAtLeastOne[i] <- simulatedRejectAtLeastOne[i] + 1
                        rejectAtSomeStage <- TRUE
                    }

                    if ((k < kMax) && (closedTest$successStop[k] || closedTest$futilityStop[k])) {
                        # rejected hypotheses remain rejected also in case of early stopping
                        simulatedRejections[(k + 1):kMax, i, ] <- simulatedRejections[(k + 1):kMax, i, ] +
                            matrix(
                                (closedTest$rejected[, k] &
                                    closedTest$selectedPopulations[1:gMax, k] |
                                    rejectedPopulationsBefore),
                                kMax - k,
                                gMax,
                                byrow = TRUE
                            )
                        break
                    }

                    rejectedPopulationsBefore <- closedTest$rejected[, k] &
                        closedTest$selectedPopulations[1:gMax, k] |
                        rejectedPopulationsBefore
                }
            }
        }

        # Leave zero accumulators at zero when no iteration reaches a stage,
        # matching the C++ engine and avoiding NaNs in expected overall values.
        stageDenominators <- pmax(iterations[, i], 1)
        for (g in 1:gMax) {
            simulatedPopulationEventsPerStage[, i, g] <- round(
                simulatedPopulationEventsPerStage[, i, g] / stageDenominators,
                1
            )
        }
        simulatedNumberOfEvents[, i] <- simulatedNumberOfEvents[, i] / stageDenominators
        simulatedSingleEventsPerStage[, i] <-
            simulatedSingleEventsPerStage[, i] / stageDenominators
        simulatedSubsetEventsPerStage[, i, ] <-
            simulatedSubsetEventsPerStage[, i, ] / stageDenominators
        simulatedNumberOfSubjects[, i] <- simulatedNumberOfSubjects[, i] / stageDenominators
        simulatedAnalysisTime[, i] <- simulatedAnalysisTime[, i] / stageDenominators

        if (kMax > 1) {
            simulatedRejections[2:kMax, i, ] <- simulatedRejections[2:kMax, i, ] -
                simulatedRejections[1:(kMax - 1), i, ]
            stopping <- cumsum(simulatedSuccessStopping[1:(kMax - 1), i] + simulatedFutilityStopping[, i]) /
                maxNumberOfIterations
            expectedNumberOfEvents[i] <- simulatedNumberOfEvents[1, i] +
                t(1 - stopping) %*%
                (simulatedNumberOfEvents[2:kMax, i] - simulatedNumberOfEvents[1:(kMax - 1), i])
            expectedNumberOfSubjects[i] <- simulatedNumberOfSubjects[1, i] +
                t(1 - stopping) %*%
                (simulatedNumberOfSubjects[2:kMax, i] - simulatedNumberOfSubjects[1:(kMax - 1), i])
            expectedStudyDuration[i] <- simulatedAnalysisTime[1, i] +
                t(1 - stopping) %*%
                (simulatedAnalysisTime[2:kMax, i] - simulatedAnalysisTime[1:(kMax - 1), i])
        } else {
            expectedNumberOfEvents[i] <- simulatedNumberOfEvents[1, i]
            expectedNumberOfSubjects[i] <- simulatedNumberOfSubjects[1, i]
            expectedStudyDuration[i] <- simulatedAnalysisTime[1, i]
        }
    }

    simulatedConditionalPower[1, ] <- NA_real_
    if (kMax > 1) {
        for (k in 2:kMax) {
            # Average over trials continuing from the preceding completed analysis.
            # Missing-event counts also include trials that failed at earlier stages.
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

    ## set parameter types in simulationResults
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
        stopRuntimeIssue(
            "internal error, simulation not possible due to numerical overflow",
            functionName = ".getSimulationEnrichmentSurvivalPatientWiseBasic"
        )
    }

    .addStudyDurationToDesignPlan(simulationResults)

    data <- data.frame(
        iterationNumber = dataIterationNumber,
        stageNumber = dataStageNumber,
        populationNumber = dataArmNumber,
        omegaMax = dataAlternative,
        effect = dataEffect,
        numberOfEvents = dataNumberOfEvents,
        analysisTime = dataAnalysisTime,
        numberOfSubjects = dataNumberOfSubjects,
        effectEstimate = dataEffectEstimate,
        testStatistics = dataTestStatistics,
        pValue = dataPValuesSeparate,
        conditionalCriticalValue = round(dataConditionalCriticalValue, 6),
        conditionalPowerAchieved = round(dataConditionalPowerAchieved, 6),
        rejectPerStage = dataRejectPerStage,
        successStop = dataSuccessStop,
        futilityPerStage = dataFutilityStop
    )

    if (!is.null(pathEffects)) {
        data$futilityBoundZValue <- dataFutilityBoundZValue
    }
    data <- data[!is.na(data$effectEstimate), ]
    simulationResults$.data <- data
    simulationResults$.rawData <- .createSimulationSurvivalRawData(
        rawDataSets,
        enrichment = TRUE
    )

    .addObservedDropoutProportions(simulationResults, dropoutRecords, cols, gMax)

    return(simulationResults)
}
