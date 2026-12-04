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

#' @include f_logger.R
NULL

.getStageResultsGeneral <- function(
        ...,
        design,
        dataInput,
        thetaH0 = C_THETA_H0_GENERAL_DEFAULT,
        directionUpper = NA,
        stage = NA_integer_,
        userFunctionCallEnabled = FALSE,
        tailUpper = NULL) {
    .assertIsDatasetGeneral(dataInput)
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design, stage = stage)
    directionUpper <- .assertIsValidDirectionUpper(directionUpper, design,
        objectType = "analysis", userFunctionCallEnabled = userFunctionCallEnabled,
        default = C_DIRECTION_UPPER_DEFAULT
    )
    thetaH0 <- .getDefaultThetaH0(dataInput, thetaH0)
    # Confidence interval inversion requests a tail independently of the design direction.
    if (is.null(tailUpper)) {
        tailUpper <- !isFALSE(directionUpper)
    }

    estimates <- dataInput$getEstimatesUpTo(stage)
    standardErrors <- dataInput$getStandardErrorsUpTo(stage)
    degreesOfFreedom <- dataInput$getDegreesOfFreedomUpTo(stage)

    testStatistics <- (estimates - thetaH0) / standardErrors
    pValues <- stats::pt(testStatistics, df = degreesOfFreedom, lower.tail = !tailUpper)

    informations <- 1 / standardErrors^2
    overallInformations <- cumsum(informations)
    overallEstimates <- cumsum(informations * estimates) / overallInformations
    overallStandardErrors <- 1 / sqrt(overallInformations)
    overallDegreesOfFreedom <- overallInformations^2 /
        cumsum(informations^2 / degreesOfFreedom)
    overallTestStatistics <- (overallEstimates - thetaH0) / overallStandardErrors
    overallPValues <- stats::pt(overallTestStatistics,
        df = overallDegreesOfFreedom, lower.tail = !tailUpper
    )

    weightsInverseNormal <- .getWeightsInverseNormal(design)
    weightsFisher <- .getWeightsFisher(design)
    combInverseNormal <- rep(NA_real_, stage)
    combFisher <- rep(NA_real_, stage)
    for (k in seq_len(stage)) {
        combInverseNormal[k] <-
            (weightsInverseNormal[seq_len(k)] %*% .getOneMinusQNorm(pValues[seq_len(k)])) /
            sqrt(sum(weightsInverseNormal[seq_len(k)]^2))
        combFisher[k] <- prod(pValues[seq_len(k)]^weightsFisher[seq_len(k)])
    }

    return(StageResultsGeneral$new(
        design = design,
        dataInput = dataInput,
        stage = as.integer(stage),
        pValues = .fillWithNAs(pValues, design$kMax),
        testStatistics = .fillWithNAs(testStatistics, design$kMax),
        effectSizes = .fillWithNAs(overallEstimates, design$kMax),
        overallPValues = .fillWithNAs(overallPValues, design$kMax),
        overallTestStatistics = .fillWithNAs(overallTestStatistics, design$kMax),
        overallEstimates = .fillWithNAs(overallEstimates, design$kMax),
        overallStandardErrors = .fillWithNAs(overallStandardErrors, design$kMax),
        overallDegreesOfFreedom = .fillWithNAs(overallDegreesOfFreedom, design$kMax),
        combInverseNormal = .fillWithNAs(combInverseNormal, design$kMax),
        combFisher = .fillWithNAs(combFisher, design$kMax),
        weightsInverseNormal = weightsInverseNormal,
        weightsFisher = weightsFisher,
        thetaH0 = thetaH0,
        directionUpper = directionUpper
    ))
}

.getGeneralRepeatedConfidenceIntervalStatistic <- function(
        design,
        dataInput,
        stage,
        theta,
        tailUpper,
        parameterName = NULL) {
    stageResults <- .getStageResultsGeneral(
        design = design,
        dataInput = dataInput,
        stage = stage,
        thetaH0 = theta,
        tailUpper = tailUpper
    )
    if (is.null(parameterName)) {
        parameterName <- ifelse(.isTrialDesignGroupSequential(design),
            "overallPValues",
            ifelse(.isTrialDesignInverseNormalOrFixed(design), "combInverseNormal", "combFisher")
        )
    }
    value <- stageResults[[parameterName]][stage]
    if (.isTrialDesignGroupSequential(design) && identical(parameterName, "overallPValues")) {
        value <- .getOneMinusQNorm(value)
    }
    return(value)
}

.getGeneralRepeatedConfidenceIntervalRoot <- function(
        design,
        dataInput,
        stage,
        tailUpper,
        target,
        tolerance,
        parameterName = NULL) {
    objective <- function(theta) {
        .getGeneralRepeatedConfidenceIntervalStatistic(
            design = design,
            dataInput = dataInput,
            stage = stage,
            theta = theta,
            tailUpper = tailUpper,
            parameterName = parameterName
        ) - target
    }

    estimates <- dataInput$getEstimatesUpTo(stage)
    scale <- max(c(abs(estimates), dataInput$getStandardErrorsUpTo(stage), 1), na.rm = TRUE)
    lower <- min(estimates, na.rm = TRUE) - scale
    upper <- max(estimates, na.rm = TRUE) + scale
    iterations <- 0L
    while (objective(lower) * objective(upper) > 0 && iterations < 50L) {
        scale <- scale * 2
        lower <- min(estimates, na.rm = TRUE) - scale
        upper <- max(estimates, na.rm = TRUE) + scale
        iterations <- iterations + 1L
    }
    if (objective(lower) * objective(upper) > 0) {
        return(NA_real_)
    }

    return(.getOneDimensionalRoot(objective,
        lower = lower,
        upper = upper,
        tolerance = tolerance,
        callingFunctionInformation = paste0("General repeated confidence interval, stage ", stage)
    ))
}

.getRepeatedConfidenceIntervalsGeneral <- function(
        design,
        dataInput,
        ...,
        directionUpper = NA,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design)
    criticalValues <- .getCriticalValues(design)
    criticalValues[is.infinite(criticalValues) & criticalValues > 0] <- C_QNORM_MAXIMUM
    criticalValues[is.infinite(criticalValues) & criticalValues < 0] <- C_QNORM_MINIMUM

    if (.isTrialDesignFisher(design)) {
        bounds <- design$alpha0Vec
        border <- C_ALPHA_0_VEC_DEFAULT
        conditionFunction <- .isFirstValueSmallerThanSecondValue
    } else {
        bounds <- .getFutilityBounds(design)
        border <- C_FUTILITY_BOUNDS_DEFAULT
        conditionFunction <- .isFirstValueGreaterThanSecondValue
    }

    result <- matrix(NA_real_, nrow = 2, ncol = design$kMax)
    futilityCorrection <- rep(NA_real_, design$kMax)
    for (k in seq_len(stage)) {
        if (criticalValues[k] >= C_QNORM_MAXIMUM) {
            next
        }
        result[1, k] <- .getGeneralRepeatedConfidenceIntervalRoot(
            design, dataInput, k, TRUE, criticalValues[k], tolerance
        )
        result[2, k] <- .getGeneralRepeatedConfidenceIntervalRoot(
            design, dataInput, k, FALSE, criticalValues[k], tolerance
        )
        if (!anyNA(result[, k])) {
            result[, k] <- sort(result[, k])
        }

        if (k > 1 && !is.na(bounds[k - 1]) &&
                conditionFunction(bounds[k - 1], border) && design$bindingFutility) {
            parameterName <- NULL
            if (.isTrialDesignFisher(design)) {
                parameterName <- "pValues"
            }
            correctionDirectionUpper <- ifelse(is.na(directionUpper), TRUE, directionUpper)
            futilityCorrection[k] <- .getGeneralRepeatedConfidenceIntervalRoot(
                design = design,
                dataInput = dataInput,
                stage = k - 1,
                tailUpper = correctionDirectionUpper,
                target = bounds[k - 1],
                tolerance = tolerance,
                parameterName = parameterName
            )
            if (isTRUE(correctionDirectionUpper)) {
                result[1, k] <- min(c(futilityCorrection[2:k], result[1, k]), na.rm = TRUE)
            } else {
                result[2, k] <- max(c(futilityCorrection[2:k], result[2, k]), na.rm = TRUE)
            }
        }
    }
    return(result)
}

.getAnalysisResultsGeneral <- function(
        ...,
        design,
        dataInput,
        directionUpper = NA,
        thetaH0 = C_THETA_H0_GENERAL_DEFAULT,
        nPlanned = NA_real_,
        allocationRatioPlanned = C_ALLOCATION_RATIO_DEFAULT,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    .assertIsDatasetGeneral(dataInput)
    .assertIsValidTolerance(tolerance)
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design)

    if (.isTrialDesignGroupSequential(design)) {
        results <- AnalysisResultsGroupSequential$new(design = design, dataInput = dataInput)
    } else if (.isTrialDesignInverseNormalOrFixed(design)) {
        results <- AnalysisResultsInverseNormal$new(design = design, dataInput = dataInput)
    } else if (.isTrialDesignFisher(design)) {
        results <- AnalysisResultsFisher$new(design = design, dataInput = dataInput)
    } else {
        .stopWithWrongDesignMessage(design, inclusiveConditionalDunnett = FALSE)
    }

    stageResults <- .getStageResultsGeneral(
        design = design,
        dataInput = dataInput,
        stage = stage,
        thetaH0 = thetaH0,
        directionUpper = directionUpper
    )
    results$.setStageResults(stageResults)
    .setValueAndParameterType(results, "thetaH0", thetaH0, C_THETA_H0_GENERAL_DEFAULT)
    .setValueAndParameterType(results, "directionUpper", directionUpper, C_DIRECTION_UPPER_DEFAULT)

    results$testActions <- getTestActions(stageResults = stageResults)
    results$.setParameterType("testActions", C_PARAM_GENERATED)

    repeatedConfidenceIntervals <- .getRepeatedConfidenceIntervalsGeneral(
        design = design,
        dataInput = dataInput,
        stage = stage,
        directionUpper = directionUpper,
        tolerance = tolerance
    )
    results$repeatedConfidenceIntervalLowerBounds <- repeatedConfidenceIntervals[1, ]
    results$repeatedConfidenceIntervalUpperBounds <- repeatedConfidenceIntervals[2, ]
    results$repeatedPValues <- getRepeatedPValues(stageResults = stageResults, tolerance = tolerance)
    for (parameterName in c(
            "repeatedConfidenceIntervalLowerBounds",
            "repeatedConfidenceIntervalUpperBounds",
            "repeatedPValues")) {
        results$.setParameterType(parameterName, C_PARAM_GENERATED)
    }

    if (design$kMax > 1) {
        finalPValue <- getFinalPValue(stageResults, showWarnings = FALSE)
        results$finalPValues <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = finalPValue$pFinal,
            finalStage = finalPValue$finalStage
        )
        results$finalStage <- finalPValue$finalStage
        results$.setParameterType("finalPValues", C_PARAM_GENERATED)
        results$.setParameterType("finalStage", C_PARAM_GENERATED)

        finalStage <- finalPValue$finalStage
        if (.isTrialDesignGroupSequential(design)) {
            final <- .getFinalConfidenceIntervalGeneralGroupSequential(
                design, stageResults, finalStage, tolerance
            )
        } else {
            final <- list(
                finalConfidenceInterval = repeatedConfidenceIntervals[, finalStage],
                medianUnbiased = mean(repeatedConfidenceIntervals[, finalStage])
            )
        }
        results$finalConfidenceIntervalLowerBounds <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = final$finalConfidenceInterval[1],
            finalStage = finalStage
        )
        results$finalConfidenceIntervalUpperBounds <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = final$finalConfidenceInterval[2],
            finalStage = finalStage
        )
        results$medianUnbiasedEstimates <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = final$medianUnbiased,
            finalStage = finalStage
        )
        for (parameterName in c(
                "finalConfidenceIntervalLowerBounds",
                "finalConfidenceIntervalUpperBounds",
                "medianUnbiasedEstimates")) {
            results$.setParameterType(parameterName, C_PARAM_GENERATED)
        }
    }

    for (parameterName in c(
            "normalApproximation", "equalVariances", "assumedStDev", "thetaH1",
            "nPlanned", "allocationRatioPlanned", "conditionalPower",
            "conditionalRejectionProbabilities")) {
        results$.setParameterType(parameterName, C_PARAM_NOT_APPLICABLE)
    }

    return(results)
}

.getFinalConfidenceIntervalGeneralGroupSequential <- function(
        design,
        stageResults,
        finalStage,
        tolerance) {
    if (is.na(finalStage)) {
        return(list(
            finalStage = finalStage,
            medianUnbiased = NA_real_,
            finalConfidenceInterval = rep(NA_real_, 2)
        ))
    }

    standardError <- stageResults$overallStandardErrors[finalStage]
    if (finalStage == 1 || (.isNoEarlyEfficacy(design) && !design$bindingFutility)) {
        medianUnbiased <- stageResults$overallEstimates[finalStage]
        criticalValue <- stats::qt(design$alpha / design$sided,
            df = stageResults$overallDegreesOfFreedom[finalStage], lower.tail = FALSE
        )
        finalConfidenceInterval <- medianUnbiased + c(-1, 1) * criticalValue * standardError
    } else {
        directionSign <- ifelse(isFALSE(stageResults$directionUpper), -1, 1)
        effects <- vapply(
            c("finalConfidenceIntervalGeneralLower", "medianUnbiasedGeneral", "finalConfidenceIntervalGeneralUpper"),
            function(case) {
                return(.getDecisionMatrixRoot(
                    design = design,
                    stage = finalStage,
                    stageResults = stageResults,
                    tolerance = tolerance,
                    firstParameterName = "overallPValues",
                    case = case
                ))
            },
            numeric(1),
            USE.NAMES = FALSE
        )
        effects <- stageResults$thetaH0 + directionSign * effects * standardError
        medianUnbiased <- effects[2]
        finalConfidenceInterval <- effects[c(1, 3)]
        if (directionSign < 0) {
            finalConfidenceInterval <- rev(finalConfidenceInterval)
        }
    }

    return(list(
        finalStage = finalStage,
        medianUnbiased = medianUnbiased,
        finalConfidenceInterval = finalConfidenceInterval
    ))
}

.getFinalConfidenceIntervalGeneral <- function(
        ...,
        design,
        dataInput,
        directionUpper = NA,
        thetaH0 = C_THETA_H0_GENERAL_DEFAULT,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design)
    if (.isTrialDesignGroupSequential(design) && design$kMax > 1) {
        stageResults <- .getStageResultsGeneral(
            design = design,
            dataInput = dataInput,
            stage = stage,
            thetaH0 = thetaH0,
            directionUpper = directionUpper
        )
        finalStage <- getFinalPValue(stageResults, showWarnings = FALSE)$finalStage
        return(.getFinalConfidenceIntervalGeneralGroupSequential(
            design, stageResults, finalStage, tolerance
        ))
    }

    intervals <- .getRepeatedConfidenceIntervalsGeneral(
        design = design,
        dataInput = dataInput,
        stage = stage,
        directionUpper = directionUpper,
        tolerance = tolerance
    )
    return(list(
        finalStage = stage,
        medianUnbiased = mean(intervals[, stage]),
        finalConfidenceInterval = intervals[, stage]
    ))
}
