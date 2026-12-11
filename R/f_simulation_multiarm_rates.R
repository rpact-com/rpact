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

#' @include f_simulation_multiarm.R
NULL

.getSimulationRatesMultiArmStageSubjects <- function(
        ...,
        stage,
        directionUpper,
        conditionalPower,
        conditionalCriticalValue,
        plannedSubjects,
        allocationRatioPlanned,
        selectedArms,
        thetaH0,
        piTreatmentsH1,
        piControlH1,
        overallRates,
        overallRatesControl,
        minNumberOfSubjectsPerStage,
        maxNumberOfSubjectsPerStage) {
    stage <- stage - 1 # to be consistent with non-multiarm situation
    gMax <- nrow(overallRates)

    if (!is.na(conditionalPower)) {
        if (any(selectedArms[1:gMax, stage + 1], na.rm = TRUE)) {
            if (is.na(piControlH1)) {
                piAssumedControlH1 <- overallRatesControl[stage]
            } else {
                piAssumedControlH1 <- piControlH1
            }
            if (is.na(piTreatmentsH1)) {
                piAssumedH1 <- .applyDirectionOfAlternative(
                    overallRates[selectedArms[1:gMax, stage + 1], stage],
                    directionUpper,
                    type = "minMax", phase = "planning"
                )
            } else {
                piAssumedH1 <- piTreatmentsH1
            }
            fm <- .getFarringtonManningValues(
                rate1 = piAssumedH1, rate2 = piAssumedControlH1, theta = thetaH0,
                allocation = allocationRatioPlanned[stage], method = "diff"
            )

            if (conditionalCriticalValue[stage] > 8) {
                newSubjects <- maxNumberOfSubjectsPerStage[stage + 1]
            } else {
                newSubjects <- (max(0, conditionalCriticalValue[stage] *
                    sqrt(fm$ml1 * (1 - fm$ml1) +
                        fm$ml2 * (1 - fm$ml2) * allocationRatioPlanned[stage]) +
                    .getQNorm(conditionalPower) * sqrt(piAssumedH1 * (1 - piAssumedH1) +
                        piAssumedControlH1 * (1 - piAssumedControlH1) * allocationRatioPlanned[stage])))^2 /
                    (max(1e-07, (2 * directionUpper - 1) * (piAssumedH1 - piAssumedControlH1 - thetaH0)))^2
                newSubjects <- min(
                    max(minNumberOfSubjectsPerStage[stage + 1], newSubjects),
                    maxNumberOfSubjectsPerStage[stage + 1]
                )
            }
        } else {
            newSubjects <- 0
        }
    } else {
        newSubjects <- plannedSubjects[stage + 1] - plannedSubjects[stage]
    }
    return(newSubjects)
}

.getMultiArmRatesPathFutilityBounds <- function(designPlan, stageResults, scenarioRate, activeStages, weights) {
    design <- designPlan$.design
    controlRow <- nrow(stageResults$subjectsPerStage)
    bounds <- rep(NA_real_, design$kMax - 1L)
    for (stage in activeStages) {
        prefix <- seq_len(stage)
        # All retained arms receive the same increment. Read one actual arm size per stage
        # and the actual (truncated) control size, including stages with no futility stop.
        arm <- match(TRUE, stageResults$selectedArms[-controlRow, stage])
        if (is.na(arm)) {
            break
        }
        sizes <- list(n1 = stageResults$subjectsPerStage[arm, prefix],
            n2 = stageResults$subjectsPerStage[controlRow, prefix],
            weights = weights[[stage]])
        value <- design$futilityBounds[stage]
        if (design$futilityBoundsScale == "treatmentEffect") {
            bounds[stage] <- .getSimulationRatesBoundary(designPlan, stage, value, toZ = TRUE, sizes = sizes)
        } else {
            bounds[stage] <- value * sqrt(.getSimulationRatesWaldInformation(
                sizes, scenarioRate, designPlan$piControl, designPlan$thetaH0))
        }
    }
    return(bounds)
}

.getSimulatedStageRatesMultiArm <- function(
        design,
        directionUpper,
        piVector,
        piControl,
        plannedSubjects,
        typeOfSelection,
        effectMeasure,
        adaptations,
        epsilonValue,
        rValue,
        threshold,
        allocationRatioPlanned,
        minNumberOfSubjectsPerStage,
        maxNumberOfSubjectsPerStage,
        conditionalPower,
        thetaH0,
        piTreatmentsH1,
        piControlH1,
        calcSubjectsFunction,
        calcSubjectsFunctionIsUserDefined,
        selectArmsFunction) {
    kMax <- length(plannedSubjects)
    gMax <- length(piVector)
    simRates <- matrix(NA_real_, nrow = gMax + 1, ncol = kMax)
    overallEffectSizes <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    subjectsPerStage <- matrix(NA_real_, nrow = gMax + 1, ncol = kMax)
    testStatistics <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    overallTestStatistics <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    separatePValues <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    conditionalCriticalValue <- rep(NA_real_, kMax - 1)
    conditionalPowerPerStage <- rep(NA_real_, kMax)
    selectedArms <- matrix(FALSE, nrow = gMax + 1, ncol = kMax)
    selectedArms[, 1] <- TRUE
    adjustedPValues <- rep(NA_real_, kMax)
    overallRates <- matrix(NA_real_, nrow = gMax, ncol = kMax)
    overallRatesControl <- rep(NA_real_, kMax)

    if (.isTrialDesignFisher(design)) {
        weights <- .getWeightsFisher(design)
    } else {
        weights <- .getWeightsInverseNormal(design)
    }

    for (k in 1:kMax) {
        if (k == 1) {
            subjectsPerStage[gMax + 1, k] <- trunc(plannedSubjects[k] / allocationRatioPlanned[k])
        } else {
            subjectsPerStage[gMax + 1, k] <- trunc((plannedSubjects[k] - plannedSubjects[k - 1]) / allocationRatioPlanned[k])
        }
        simRates[gMax + 1, k] <- stats::rbinom(1, subjectsPerStage[gMax + 1, k], piControl) / subjectsPerStage[gMax + 1, k]

        for (treatmentArm in (1:gMax)) {
            if (selectedArms[treatmentArm, k]) {
                if (k == 1) {
                    subjectsPerStage[treatmentArm, k] <- plannedSubjects[k]
                } else {
                    subjectsPerStage[treatmentArm, k] <- plannedSubjects[k] - plannedSubjects[k - 1]
                }

                simRates[treatmentArm, k] <- stats::rbinom(1, subjectsPerStage[treatmentArm, k], piVector[treatmentArm]) /
                    subjectsPerStage[treatmentArm, k]

                rateDifference <- simRates[treatmentArm, k] - simRates[gMax + 1, k] - thetaH0
                if (rateDifference == 0) {
                    testStatistics[treatmentArm, k] <- 0
                } else {
                    fm <- .getFarringtonManningValues(
                        rate1 = simRates[treatmentArm, k], rate2 = simRates[gMax + 1, k],
                        theta = thetaH0,
                        allocation = subjectsPerStage[treatmentArm, k] / subjectsPerStage[gMax + 1, k],
                        method = "diff"
                    )
                    testStatistics[treatmentArm, k] <- (2 * directionUpper - 1) *
                        rateDifference / sqrt(fm$ml1 * (1 - fm$ml1) / subjectsPerStage[treatmentArm, k] +
                            fm$ml2 * (1 - fm$ml2) / subjectsPerStage[gMax + 1, k])
                }

                separatePValues[treatmentArm, k] <- 1 - stats::pnorm(testStatistics[treatmentArm, k])

                overallRates[treatmentArm, k] <- subjectsPerStage[treatmentArm, 1:k] %*%
                    simRates[treatmentArm, 1:k] / sum(subjectsPerStage[treatmentArm, 1:k])

                overallRatesControl[k] <- subjectsPerStage[gMax + 1, 1:k] %*%
                    simRates[gMax + 1, 1:k] / sum(subjectsPerStage[gMax + 1, 1:k])

                overallEffectSizes[treatmentArm, k] <- (2 * directionUpper - 1) *
                    (overallRates[treatmentArm, k] - overallRatesControl[k])

                overallRateDifference <- overallRates[treatmentArm, k] - overallRatesControl[k] - thetaH0
                if (overallRateDifference == 0) {
                    overallTestStatistics[treatmentArm, k] <- 0
                } else if (thetaH0 == 0) {
                    rmOverall <- (allocationRatioPlanned[k] * overallRates[treatmentArm, k] +
                        overallRatesControl[k]) / (allocationRatioPlanned[k] + 1)
                    overallTestStatistics[treatmentArm, k] <- overallEffectSizes[treatmentArm, k] /
                        sqrt(rmOverall * (1 - rmOverall) * (
                            1 / sum(subjectsPerStage[treatmentArm, 1:k]) +
                            1 / sum(subjectsPerStage[gMax + 1, 1:k])
                            ))
                } else {
                    activeSubjects <- sum(subjectsPerStage[treatmentArm, 1:k])
                    controlSubjects <- sum(subjectsPerStage[gMax + 1, 1:k])
                    fmOverall <- .getFarringtonManningValues(
                        rate1 = overallRates[treatmentArm, k], rate2 = overallRatesControl[k],
                        theta = thetaH0, allocation = activeSubjects / controlSubjects, method = "diff"
                    )
                    overallTestStatistics[treatmentArm, k] <- (2 * directionUpper - 1) * overallRateDifference /
                        sqrt(fmOverall$ml1 * (1 - fmOverall$ml1) / activeSubjects +
                            fmOverall$ml2 * (1 - fmOverall$ml2) / controlSubjects)
                }
            }
        }

        if (k < kMax) {
            if (colSums(selectedArms)[k] == 1) {
                break
            }

            # Bonferroni adjustment
            adjustedPValues[k] <- min(min(separatePValues[, k], na.rm = TRUE) *
                (colSums(selectedArms)[k] - 1), 1 - 1e-12)

            # conditional critical value to reject the null hypotheses at the next stage of the trial
            if (.isTrialDesignConditionalDunnett(design)) {
                conditionalCriticalValue[k] <- (.getOneMinusQNorm(design$alpha) -
                    .getOneMinusQNorm(adjustedPValues[k]) * sqrt(design$informationAtInterim)) /
                    sqrt(1 - design$informationAtInterim)
            } else {
                criticalValues <- .getCriticalValues(design)
                if (.isTrialDesignFisher(design)) {
                    conditionalCriticalValue[k] <- .getOneMinusQNorm(min((criticalValues[k + 1] /
                        prod(adjustedPValues[1:k]^weights[1:k]))^(1 / weights[k + 1]), 1 - 1e-07))
                } else {
                    if (criticalValues[k + 1] >= 6) {
                        conditionalCriticalValue[k] <- Inf
                    } else {
                        conditionalCriticalValue[k] <- (criticalValues[k + 1] * sqrt(design$informationRates[k + 1]) -
                            .getOneMinusQNorm(adjustedPValues[1:k]) %*% weights[1:k]) /
                            sqrt(design$informationRates[k + 1] - design$informationRates[k])
                    }
                }
            }

            if (adaptations[k]) {
                selectArmsFunctionArgs <- list(
                    effectVector = NULL,
                    stage = k,
                    directionUpper = directionUpper,
                    conditionalPower = conditionalPower,
                    conditionalCriticalValue = conditionalCriticalValue,
                    plannedSubjects = plannedSubjects,
                    allocationRatioPlanned = allocationRatioPlanned,
                    selectedArms = selectedArms,
                    thetaH0 = thetaH0,
                    piTreatmentsH1 = piTreatmentsH1,
                    piControlH1 = piControlH1,
                    overallRates = overallRates,
                    overallRatesControl = overallRatesControl
                )

                if (effectMeasure == "testStatistic") {
                    selectArmsFunctionArgs$effectVector <- overallTestStatistics[, k] + runif(gMax, -1e-05, 1e-05)
                } else if (effectMeasure == "effectEstimate") {
                    selectArmsFunctionArgs$effectVector <- overallEffectSizes[, k] + runif(gMax, -1e-05, 1e-05)
                }

                args <- list(
                    typeOfSelection = typeOfSelection,
                    epsilonValue = epsilonValue,
                    rValue = rValue,
                    threshold = threshold,
                    selectArmsFunction = selectArmsFunction,
                    selectArmsFunctionArgs = selectArmsFunctionArgs,
                    survival = FALSE
                )

                selectedArms[, k + 1] <- (selectedArms[, k] & do.call(.selectTreatmentArms, args))

                newSubjects <- calcSubjectsFunction(
                    stage = k + 1, # to be consistent with non-multiarm situation, cf. line 39
                    directionUpper = directionUpper,
                    conditionalPower = conditionalPower,
                    conditionalCriticalValue = conditionalCriticalValue,
                    plannedSubjects = plannedSubjects,
                    allocationRatioPlanned = allocationRatioPlanned,
                    selectedArms = selectedArms,
                    thetaH0 = thetaH0,
                    piTreatmentsH1 = piTreatmentsH1,
                    piControlH1 = piControlH1,
                    overallRates = overallRates,
                    overallRatesControl = overallRatesControl,
                    minNumberOfSubjectsPerStage = minNumberOfSubjectsPerStage,
                    maxNumberOfSubjectsPerStage = maxNumberOfSubjectsPerStage
                )

                if (is.null(newSubjects) || length(newSubjects) != 1 || !is.numeric(newSubjects) || is.na(newSubjects)) {
                    stopIllegalArgument(
                        "'calcSubjectsFunction' returned an illegal or undefined result (", newSubjects, "); ",
                        "the output must be a single numeric value",
                        functionName = ".getSimulatedStageRatesMultiArm",
                        parameter = "calcSubjectsFunction", value = calcSubjectsFunction,
                        diagnosticId = "simulation.subject_callback_result_invalid"
                    )
                }

                if (!is.na(conditionalPower) || calcSubjectsFunctionIsUserDefined) {
                    plannedSubjects[(k + 1):kMax] <- ceiling(sum(subjectsPerStage[gMax + 1, 1:k] *
                        allocationRatioPlanned[1:k]) + cumsum(rep(newSubjects, kMax - k)))
                }
            } else {
                selectedArms[, k + 1] <- selectedArms[, k]
            }

            if (is.na(piControlH1)) {
                piAssumedControlH1 <- overallRatesControl[k]
            } else {
                piAssumedControlH1 <- piControlH1
            }

            if (is.na(piTreatmentsH1)) {
                piAssumedH1 <- .applyDirectionOfAlternative(
                    overallRates[selectedArms[1:gMax, k], k],
                    directionUpper,
                    type = "minMax", phase = "planning"
                )
            } else {
                piAssumedH1 <- piTreatmentsH1
            }

            pim <- (allocationRatioPlanned[k] * piAssumedH1 + piAssumedControlH1) / (1 + allocationRatioPlanned[k])

            if (piAssumedH1 * (1 - piAssumedH1) + piAssumedControlH1 * (1 - piAssumedControlH1) == 0) {
                thetaStandardized <- 0
            } else {
                thetaStandardized <- sqrt(allocationRatioPlanned[k]) / (1 + allocationRatioPlanned[k]) *
                    ((piAssumedH1 - piAssumedControlH1) * sqrt(1 + allocationRatioPlanned[k]) /
                        sqrt(piAssumedH1 * (1 - piAssumedH1) + allocationRatioPlanned[k] *
                            piAssumedControlH1 * (1 - piAssumedControlH1)) +
                        sign(piAssumedH1 - piAssumedControlH1) * conditionalCriticalValue[k] *
                            (1 - sqrt(pim * (1 - pim) + allocationRatioPlanned[k] * pim * (1 - pim)) /
                                sqrt(piAssumedH1 * (1 - piAssumedH1) + allocationRatioPlanned[k] *
                                    piAssumedControlH1 * (1 - piAssumedControlH1))) *
                            sqrt((1 + allocationRatioPlanned[k]) / (plannedSubjects[k + 1] - plannedSubjects[k]))
                    )
            }

            thetaStandardized <- (2 * directionUpper - 1) * (thetaStandardized - thetaH0)

            conditionalPowerPerStage[k] <- 1 - stats::pnorm(conditionalCriticalValue[k] -
                thetaStandardized * sqrt((1 + allocationRatioPlanned[k]) / allocationRatioPlanned[k]) *
                    sqrt(plannedSubjects[k + 1] - plannedSubjects[k]))
        }
    }
    return(list(
        subjectsPerStage = subjectsPerStage,
        allocationRatioPlanned = allocationRatioPlanned,
        overallEffectSizes = overallEffectSizes,
        testStatistics = testStatistics,
        directionUpper = directionUpper,
        overallTestStatistics = overallTestStatistics,
        overallRatesControl = overallRatesControl,
        overallRates = overallRates,
        separatePValues = separatePValues,
        conditionalCriticalValue = conditionalCriticalValue,
        conditionalPowerPerStage = conditionalPowerPerStage,
        selectedArms = selectedArms
    ))
}

#'
#' @title
#' Get Simulation Multi-Arm Rates
#'
#' @description
#' Returns the simulated power, stopping and selection probabilities, conditional power,
#' and expected sample size for testing rates in a multi-arm treatment groups testing situation.
#'
#' @param piMaxVector Range of assumed probabilities for the treatment group with
#'        highest response for \code{"linear"} and \code{"sigmoidEmax"} model,
#'        default is \code{seq(0.2, 0.5, 0.1)}.
#' @param piControl If specified, the assumed probability in the control arm
#'        for simulation and under which the sample size recalculation is performed, default is 
#'        \code{0.2}.
#' @param piTreatmentsH1 If specified, the assumed probability in the active treatment arm(s)
#'        under which the sample size recalculation is performed.
#' @param piControlH1 If specified, the assumed probability in the reference group
#'        (if different from \code{piControl}) for which the conditional power was calculated.
#' @inheritParams param_intersectionTest_MultiArm
#' @inheritParams param_typeOfSelection
#' @inheritParams param_effectMeasure
#' @inheritParams param_adaptations
#' @inheritParams param_threshold
#' @inheritParams param_effectMatrix
#' @inheritParams param_activeArms
#' @inheritParams param_successCriterion
#' @inheritParams param_typeOfShapeRates
#' @inheritParams param_typeOfSelection
#' @inheritParams param_design_multiarm
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_plannedSubjects
#' @inheritParams param_minNumberOfSubjectsPerStage
#' @inheritParams param_maxNumberOfSubjectsPerStage
#' @inheritParams param_conditionalPowerSimulation
#' @inheritParams param_maxNumberOfIterations
#' @inheritParams param_calcSubjectsFunction
#' @inheritParams param_selectArmsFunction
#' @inheritParams param_rValue
#' @inheritParams param_epsilonValue
#' @inheritParams param_gED50
#' @inheritParams param_slope
#' @inheritParams param_doseLevels
#' @inheritParams param_seed
#' @inheritParams param_three_dots
#' @inheritParams param_showStatistics
#'
#' @details
#' At given design the function simulates the power, stopping probabilities,
#' selection probabilities, and expected sample size at given number of subjects,
#' parameter configuration, and treatment arm selection rule in the multi-arm situation.
#' An allocation ratio can be specified referring to the ratio of number of
#' subjects in the active treatment groups as compared to the control group.
#'
#' For inverse normal designs, a treatment-effect limit is a rate
#' difference relative to the common control. Its Z boundary combines stagewise
#' Farrington--Manning scores evaluated at the specified difference. An effect-estimate
#' limit is null-centered and uses Wald information at the scenario rate in
#' \code{piMaxVector} (the last arm for a user-defined effect matrix).
#' Each intersection test uses the same boundary within a given stage and scenario.
#' With fixed stage sizes, the result stores these limits in \code{futilityBoundsZValueScale}, with one row per
#' interim analysis and one common column or one column per scenario in input order.
#' With sample size reassessment, the common intersection boundary uses the realized cohort sizes
#' of one retained arm and the shared control on each simulation path.
#' \code{getData(simulation)$futilityBoundZValue} reports it at reached interim analyses
#' and is NA at disabled or final analyses.
#'
#' The definition of \code{piTreatmentsH1} and/or \code{piControlH1} makes only sense if \code{kMax} > 1
#' and if \code{conditionalPower}, \code{minNumberOfSubjectsPerStage}, and
#' \code{maxNumberOfSubjectsPerStage} (or \code{calcSubjectsFunction}) are defined.
#'
#' \code{calcSubjectsFunction}\cr
#' This function returns the number of subjects at given conditional power and
#' conditional critical value for specified testing situation.
#' The function might depend on the variables
#' \code{stage},
#' \code{selectedArms},
#' \code{directionUpper},
#' \code{plannedSubjects},
#' \code{allocationRatioPlanned},
#' \code{minNumberOfSubjectsPerStage},
#' \code{maxNumberOfSubjectsPerStage},
#' \code{conditionalPower},
#' \code{conditionalCriticalValue},
#' \code{overallRates},
#' \code{overallRatesControl},
#' \code{piTreatmentsH1}, and
#' \code{piControlH1}.
#' The function has to contain the three-dots argument '...' (see examples).
#'
#' @template details_type_of_selection
#' @template return_object_simulation_results
#' @template how_to_get_help_for_generics
#'
#' @template examples_get_simulation_multiarm_rates
#' @inheritParams param_thetaH0
#'
#' @export
#'
getSimulationMultiArmRates <- function(
        design = NULL,
        ...,
        activeArms = NA_integer_, # C_ACTIVE_ARMS_DEFAULT = 3L
        effectMatrix = NULL,
        typeOfShape = c("linear", "sigmoidEmax", "userDefined"), # C_TYPE_OF_SHAPE_DEFAULT
        piMaxVector = NA_real_,
        piControl = NA_real_,
        gED50 = NA_real_,
        slope = 1,
        doseLevels = NA_real_,
        intersectionTest = c("Dunnett", "Bonferroni", "Simes", "Sidak", "Hierarchical"), # C_INTERSECTION_TEST_MULTIARMED_DEFAULT
        directionUpper = NA, # C_DIRECTION_UPPER_DEFAULT
        adaptations = NA,
        typeOfSelection = c("best", "rBest", "epsilon", "all", "userDefined"), # C_TYPE_OF_SELECTION_DEFAULT
        effectMeasure = c("effectEstimate", "testStatistic"), # C_EFFECT_MEASURE_DEFAULT
        successCriterion = c("all", "atLeastOne"), # C_SUCCESS_CRITERION_DEFAULT
        epsilonValue = NA_real_,
        rValue = NA_real_,
        threshold = -Inf,
        plannedSubjects = NA_real_,
        allocationRatioPlanned = NA_real_,
        minNumberOfSubjectsPerStage = NA_real_,
        maxNumberOfSubjectsPerStage = NA_real_,
        conditionalPower = NA_real_,
        thetaH0 = C_THETA_H0_MEANS_DEFAULT,
        piTreatmentsH1 = NA_real_,
        piControlH1 = NA_real_,
        maxNumberOfIterations = NA_integer_, # C_MAX_SIMULATION_ITERATIONS_DEFAULT
        seed = NA_real_,
        calcSubjectsFunction = NULL,
        selectArmsFunction = NULL,
        showStatistics = FALSE) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "simulation", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSimulationMultiArmRates",
            ignore = c(.getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = TRUE
            ), "showStatistics"), ...
        )
    } else {
        .assertIsTrialDesignInverseNormalOrFisherOrConditionalDunnettOrFixed(design)
        .warnInCaseOfUnknownArguments(
            functionName = "getSimulationMultiArmRates",
            ignore = "showStatistics", ...
        )
        .warnInCaseOfTwoSidedPowerArgument(...)
    }

    .assertIsOneSidedDesign(design, designType = "multi-arm", engineType = "simulation")

    planFutility <- isTRUE(design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES)
    if (planFutility) {
        design <- design$clone(deep = TRUE)
    }
    calcSubjectsFunctionIsUserDefined <- !is.null(calcSubjectsFunction)

    simulationResults <- .createSimulationResultsMultiArmObject(
        design                      = design,
        activeArms                  = activeArms,
        effectMatrix                = effectMatrix,
        typeOfShape                 = typeOfShape,
        piMaxVector                 = piMaxVector, # rates only
        piControl                   = piControl, # rates only
        gED50                       = gED50,
        slope                       = slope,
        doseLevels                  = doseLevels,
        intersectionTest            = intersectionTest,
        directionUpper              = directionUpper, # rates + survival only
        adaptations                 = adaptations,
        typeOfSelection             = typeOfSelection,
        effectMeasure               = effectMeasure,
        successCriterion            = successCriterion,
        epsilonValue                = epsilonValue,
        rValue                      = rValue,
        threshold                   = threshold,
        plannedSubjects             = plannedSubjects, # means + rates only
        allocationRatioPlanned      = allocationRatioPlanned,
        minNumberOfSubjectsPerStage = minNumberOfSubjectsPerStage, # means + rates only
        maxNumberOfSubjectsPerStage = maxNumberOfSubjectsPerStage, # means + rates only
        conditionalPower            = conditionalPower,
        thetaH0                     = thetaH0,
        piTreatmentsH1              = piTreatmentsH1, # rates only
        piControlH1                 = piControlH1, # rates only
        maxNumberOfIterations       = maxNumberOfIterations,
        seed                        = seed,
        calcSubjectsFunction        = calcSubjectsFunction, # means + rates only
        selectArmsFunction          = selectArmsFunction,
        showStatistics              = showStatistics,
        endpoint                    = "rates",
        simulationType              = "testStatisticBased",
        simulationTypeIsUserDefined = FALSE
    )

    pathBounds <- planFutility && .isTrialDesignInverseNormal(design) &&
        (!is.na(simulationResults$conditionalPower) || calcSubjectsFunctionIsUserDefined)
    if (pathBounds) {
        interim <- seq_len(design$kMax - 1L)
        activeStages <- setdiff(interim, which(!design$futilityStops))
        maxFutilityZ <- pmin(C_FUTILITY_BOUNDS_MAX_VALUE, .getCriticalValues(design, interim) - 0.01)
        weights <- lapply(interim, function(stage) {
            rates <- design$informationRates[seq_len(stage)]
            return(sqrt(diff(c(0, rates)) / rates[stage]))
        })
    } else if (planFutility) {
        .assertFixedMultiArmFutility(simulationResults, "getSimulationMultiArmRates")
        .resolvePlanFutility(simulationResults, "getSimulationMultiArmRates")
    }
    design <- simulationResults$.design
    successCriterion <- simulationResults$successCriterion
    effectMeasure <- simulationResults$effectMeasure
    adaptations <- simulationResults$adaptations
    gMax <- simulationResults$activeArms
    kMax <- simulationResults$.design$kMax
    intersectionTest <- simulationResults$intersectionTest
    typeOfSelection <- simulationResults$typeOfSelection
    effectMatrix <- t(simulationResults$effectMatrix)
    piMaxVector <- simulationResults$piMaxVector # rates only
    piControl <- simulationResults$piControl # rates only
    thetaH0 <- simulationResults$thetaH0
    piTreatmentsH1 <- simulationResults$piTreatmentsH1 # rates only
    piControlH1 <- simulationResults$piControlH1 # rates only
    conditionalPower <- simulationResults$conditionalPower
    minNumberOfSubjectsPerStage <- simulationResults$minNumberOfSubjectsPerStage
    maxNumberOfSubjectsPerStage <- simulationResults$maxNumberOfSubjectsPerStage
    maxNumberOfIterations <- simulationResults$maxNumberOfIterations
    allocationRatioPlanned <- simulationResults$allocationRatioPlanned
    calcSubjectsFunction <- simulationResults$calcSubjectsFunction
    directionUpper <- simulationResults$directionUpper

    if (length(allocationRatioPlanned) == 1) {
        allocationRatioPlanned <- rep(allocationRatioPlanned, kMax)
    }

    indices <- .getIndicesOfClosedHypothesesSystemForSimulation(gMax = gMax)

    if (.isTrialDesignConditionalDunnett(design)) {
        criticalValuesDunnett <- .getCriticalValuesDunnettForSimulation(
            alpha = design$alpha, indices = indices,
            allocationRatioPlanned = allocationRatioPlanned
        )
    }

    cols <- length(piMaxVector)

    simulatedSelections <- array(0, dim = c(kMax, cols, gMax + 1))
    simulatedRejections <- array(0, dim = c(kMax, cols, gMax))
    simulatedNumberOfActiveArms <- matrix(0, nrow = kMax, ncol = cols)
    simulatedSubjectsPerStage <- array(0, dim = c(kMax, cols, gMax + 1))
    simulatedSuccessStopping <- matrix(0, nrow = kMax, ncol = cols)
    simulatedFutilityStopping <- matrix(0, nrow = kMax - 1, ncol = cols)
    simulatedConditionalPower <- matrix(0, nrow = kMax, ncol = cols)
    simulatedRejectAtLeastOne <- rep(0, cols)
    expectedNumberOfSubjects <- rep(0, cols)
    iterations <- matrix(0, nrow = kMax, ncol = cols)

    len <- maxNumberOfIterations * kMax * gMax * cols

    dataIterationNumber <- rep(NA_real_, len)
    dataStageNumber <- rep(NA_real_, len)
    dataArmNumber <- rep(NA_real_, len)
    dataAlternative <- rep(NA_real_, len)
    dataEffect <- rep(NA_real_, len)
    dataSubjectsControlArm <- rep(NA_real_, len)
    dataSubjectsActiveArm <- rep(NA_real_, len)
    dataNumberOfSubjects <- rep(NA_real_, len)
    dataNumberOfCumulatedSubjects <- rep(NA_real_, len)
    dataSelectedForNextStage <- rep(NA, len)
    dataRejectPerStage <- rep(NA, len)
    dataFutilityStop <- rep(NA_real_, len)
    dataSuccessStop <- rep(NA, len)
    dataFutilityStop <- rep(NA, len)
    dataTestStatistics <- rep(NA_real_, len)
    dataConditionalCriticalValue <- rep(NA_real_, len)
    dataConditionalPowerAchieved <- rep(NA_real_, len)
    dataEffectEstimate <- rep(NA_real_, len)
    dataPValuesSeparate <- rep(NA_real_, len)

    index <- 1

    scenarioBounds <- simulationResults$futilityBoundsZValueScale
    pathZ <- NULL
    if (pathBounds) {
        dataFutilityBoundZValue <- rep(NA_real_, len)
    }
    useScenarioBounds <- planFutility && !pathBounds && ncol(scenarioBounds) > 1L
    if (useScenarioBounds) {
        design <- design$clone(deep = TRUE)
    }
    for (i in 1:cols) {
        if (useScenarioBounds) {
            .setPowerFutilityScenario(design, scenarioBounds[, i])
        }
        for (j in 1:maxNumberOfIterations) {
            stageResults <- .getSimulatedStageRatesMultiArm(
                design = design,
                directionUpper = directionUpper,
                piVector = effectMatrix[i, ],
                piControl = piControl,
                plannedSubjects = plannedSubjects,
                typeOfSelection = typeOfSelection,
                effectMeasure = effectMeasure,
                adaptations = adaptations,
                epsilonValue = epsilonValue,
                rValue = rValue,
                threshold = threshold,
                allocationRatioPlanned = allocationRatioPlanned,
                minNumberOfSubjectsPerStage = minNumberOfSubjectsPerStage,
                maxNumberOfSubjectsPerStage = maxNumberOfSubjectsPerStage,
                conditionalPower = conditionalPower,
                thetaH0 = thetaH0,
                piTreatmentsH1 = piTreatmentsH1,
                piControlH1 = piControlH1,
                calcSubjectsFunction = calcSubjectsFunction,
                calcSubjectsFunctionIsUserDefined = calcSubjectsFunctionIsUserDefined,
                selectArmsFunction = selectArmsFunction
            )

            if (pathBounds) {
                pathZ <- .getMultiArmRatesPathFutilityBounds(simulationResults, stageResults,
                    piMaxVector[i], activeStages, weights)
            }
            if (.isTrialDesignConditionalDunnett(design)) {
                closedTest <- .performClosedConditionalDunnettTestForSimulation(
                    stageResults = stageResults,
                    design = design, indices = indices,
                    criticalValuesDunnett = criticalValuesDunnett, successCriterion = successCriterion
                )
            } else {
                closedTest <- .performClosedCombinationTestForSimulationMultiArm(
                    stageResults = stageResults,
                    design = design, indices = indices,
                    intersectionTest = intersectionTest, successCriterion = successCriterion, pathZ = pathZ
                )
            }

            rejectAtSomeStage <- FALSE
            rejectedArmsBefore <- rep(FALSE, gMax)

            for (k in 1:kMax) {
                if (pathBounds && k < kMax && !isFALSE(design$futilityStops[k]) &&
                        (!is.finite(pathZ[k]) || pathZ[k] > maxFutilityZ[k])) {
                    stopIllegalArgument("Invalid converted futility bound at stage ", k, ".",
                        functionName = "getSimulationMultiArmRates", parameter = "futilityBounds",
                        value = design$futilityBounds, relatedParameter = "criticalValues",
                        relatedValue = design$criticalValues,
                        constraint = "finite Z boundary within the continuation region at every reached interim",
                        context = list(stage = k, iteration = j, scenario = i, zValue = pathZ[k]),
                        diagnosticId = "futility.multiarm_rates_path_bound")
                }
                simulatedRejections[k, i, ] <- simulatedRejections[k, i, ] +
                    (closedTest$rejected[, k] & closedTest$selectedArms[1:gMax, k] | rejectedArmsBefore)
                simulatedSelections[k, i, ] <- simulatedSelections[k, i, ] + closedTest$selectedArms[, k]

                simulatedNumberOfActiveArms[k, i] <- simulatedNumberOfActiveArms[k, i] + sum(closedTest$selectedArms[, k])

                if (!anyNA(closedTest$successStop)) {
                    simulatedSuccessStopping[k, i] <- simulatedSuccessStopping[k, i] + closedTest$successStop[k]
                }

                if ((kMax > 1) && (k < kMax)) {
                    if (!anyNA(closedTest$futilityStop)) {
                        simulatedFutilityStopping[k, i] <- simulatedFutilityStopping[k, i] +
                            (closedTest$futilityStop[k] && !closedTest$successStop[k])
                    }
                    if (!closedTest$successStop[k] && !closedTest$futilityStop[k]) {
                        simulatedConditionalPower[k + 1, i] <- simulatedConditionalPower[k + 1, i] +
                            stageResults$conditionalPowerPerStage[k]
                    }
                }

                iterations[k, i] <- iterations[k, i] + 1

                for (g in (1:(gMax + 1))) {
                    if (!is.na(stageResults$subjectsPerStage[g, k])) {
                        simulatedSubjectsPerStage[k, i, g] <- simulatedSubjectsPerStage[k, i, g] +
                            stageResults$subjectsPerStage[g, k]
                    }
                }

                for (g in 1:gMax) {
                    dataIterationNumber[index] <- j
                    dataStageNumber[index] <- k
                    dataArmNumber[index] <- g
                    dataAlternative[index] <- piMaxVector[i]
                    dataEffect[index] <- effectMatrix[i, g]
                    dataSubjectsControlArm[index] <- round(stageResults$subjectsPerStage[gMax + 1, k], 1)
                    dataSubjectsActiveArm[index] <- round(stageResults$subjectsPerStage[g, k], 1)
                    dataNumberOfSubjects[index] <- round(sum(stageResults$subjectsPerStage[, k], na.rm = TRUE), 1)
                    dataNumberOfCumulatedSubjects[index] <- round(sum(stageResults$subjectsPerStage[, 1:k], na.rm = TRUE), 1)
                    if (k < kMax) {
                        dataSelectedForNextStage[index] <- closedTest$selectedArms[g, k + 1]
                    }
                    dataRejectPerStage[index] <- closedTest$rejected[g, k]
                    dataTestStatistics[index] <- stageResults$testStatistics[g, k]
                    dataSuccessStop[index] <- closedTest$successStop[k]
                    if (k < kMax) {
                        if (pathBounds) {
                            dataFutilityBoundZValue[index] <- pathZ[k]
                        }
                        dataFutilityStop[index] <- closedTest$futilityStop[k]
                        dataConditionalCriticalValue[index] <- stageResults$conditionalCriticalValue[k]
                    }
                    if (k > 1L) {
                        dataConditionalPowerAchieved[index] <- stageResults$conditionalPowerPerStage[k - 1L]
                    }
                    dataEffectEstimate[index] <- stageResults$overallEffectSizes[g, k]
                    dataPValuesSeparate[index] <- closedTest$separatePValues[g, k]

                    index <- index + 1
                }

                if (!rejectAtSomeStage && any(closedTest$rejected[, k] &
                        closedTest$selectedArms[1:gMax, k] | rejectedArmsBefore)) {
                    simulatedRejectAtLeastOne[i] <- simulatedRejectAtLeastOne[i] + 1
                    rejectAtSomeStage <- TRUE
                }

                if ((k < kMax) && (closedTest$successStop[k] || closedTest$futilityStop[k])) {
                    # rejected hypotheses remain rejected also in case of early stopping
                    simulatedRejections[(k + 1):kMax, i, ] <- simulatedRejections[(k + 1):kMax, i, ] +
                        matrix((closedTest$rejected[, k] & closedTest$selectedArms[1:gMax, k] | rejectedArmsBefore),
                            kMax - k, gMax,
                            byrow = TRUE
                        )
                    break
                }

                rejectedArmsBefore <- closedTest$rejected[, k] & closedTest$selectedArms[1:gMax, k] | rejectedArmsBefore
            }
        }

        simulatedSubjectsPerStage[is.na(simulatedSubjectsPerStage)] <- 0

        simulatedSubjectsPerStage[, i, ] <- simulatedSubjectsPerStage[, i, ] / iterations[, i]

        if (kMax > 1) {
            simulatedRejections[2:kMax, i, ] <- simulatedRejections[2:kMax, i, ] -
                simulatedRejections[1:(kMax - 1), i, ]

            stopping <- cumsum(simulatedSuccessStopping[1:(kMax - 1), i] +
                simulatedFutilityStopping[, i]) / maxNumberOfIterations

            expectedNumberOfSubjects[i] <- sum(simulatedSubjectsPerStage[1, i, ] +
                t(1 - stopping) %*% simulatedSubjectsPerStage[2:kMax, i, ])
        } else {
            expectedNumberOfSubjects[i] <- sum(simulatedSubjectsPerStage[1, i, ])
        }
    }

    simulatedConditionalPower[1, ] <- NA_real_
    if (kMax > 1) {
        simulatedConditionalPower[2:kMax, ] <- as.matrix(simulatedConditionalPower[2:kMax, ] / iterations[2:kMax, ])
    }
    simulationResults$rejectAtLeastOne <- simulatedRejectAtLeastOne / maxNumberOfIterations
    simulationResults$numberOfSelectedArms <- simulatedNumberOfActiveArms / iterations - 1
    .addDeprecatedFieldValues(
        simulationResults, "numberOfActiveArms",
        simulationResults$numberOfSelectedArms, "2026-07-13"
    )
    simulationResults$.setParameterType(
        "numberOfSelectedArms",
        ifelse(gMax == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
    )

    simulationResults$selectedArms <- simulatedSelections / maxNumberOfIterations
    simulationResults$.setParameterType(
        "selectedArms",
        ifelse(gMax == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
    )
    simulationResults$rejectedArmsPerStage <- simulatedRejections / maxNumberOfIterations
    simulationResults$successPerStage <- simulatedSuccessStopping / maxNumberOfIterations
    if (gMax == 1) {
        simulationResults$.setParameterType("successPerStage", C_PARAM_NOT_APPLICABLE)
    }
    simulationResults$futilityPerStage <- simulatedFutilityStopping / maxNumberOfIterations
    simulationResults$futilityStop <- base::colSums(simulatedFutilityStopping / maxNumberOfIterations)
    if (kMax > 1) {
        simulationResults$earlyStop <- simulationResults$futilityPerStage +
            simulationResults$successPerStage[1:(kMax - 1), ]
        simulationResults$.setParameterType("earlyStop", C_PARAM_GENERATED)
        simulationResults$conditionalPowerAchieved <- simulatedConditionalPower
    }
    simulationResults$sampleSizes <- simulatedSubjectsPerStage
    simulationResults$expectedNumberOfSubjects <- expectedNumberOfSubjects
    simulationResults$iterations <- iterations

    if (!all(is.na(simulationResults$conditionalPowerAchieved))) {
        simulationResults$.setParameterType("conditionalPowerAchieved", C_PARAM_GENERATED)
    }

    if (any(simulationResults$rejectedArmsPerStage < 0)) {
        stopRuntimeIssue(
            "internal error, simulation not possible due to numerical overflow",
            functionName = "getSimulationMultiArmRates"
        )
    }

    data <- data.frame(
        iterationNumber = dataIterationNumber,
        stageNumber = dataStageNumber,
        activeArm = dataArmNumber,
        piMax = dataAlternative,
        effect = dataEffect,
        numberOfSubjects = dataNumberOfSubjects,
        numberOfCumulatedSubjects = dataNumberOfCumulatedSubjects,
        subjectsControlArm = dataSubjectsControlArm,
        subjectsActiveArm = dataSubjectsActiveArm,
        effectEstimate = dataEffectEstimate,
        testStatistics = dataTestStatistics,
        pValue = dataPValuesSeparate,
        conditionalCriticalValue = round(dataConditionalCriticalValue, 6),
        conditionalPowerAchieved = round(dataConditionalPowerAchieved, 6),
        selectedForNextStage = dataSelectedForNextStage,
        rejectPerStage = dataRejectPerStage,
        successStop = dataSuccessStop,
        futilityPerStage = dataFutilityStop
    )

    if (pathBounds) {
        data$futilityBoundZValue <- dataFutilityBoundZValue
    }
    data <- data[!is.na(data$effectEstimate), ]
    simulationResults$.data <- data

    return(simulationResults)
}
