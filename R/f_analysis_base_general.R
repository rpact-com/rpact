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

#'
#' @title
#' Calculate Stage Results for General Estimates
#'
#' @description
#' Combines independent stage estimates by inverse-variance weighting and calculates stage-
#' wise and cumulative test statistics and p-values.
#'
#' @param ... Optional arguments used to determine the analysis stage.
#' @param design Trial design.
#' @param dataInput DatasetGeneral containing stage estimates and standard errors.
#' @param thetaH0 Effect under the null hypothesis.
#' @param directionUpper Direction of the alternative. Internal interval calculations supply
#'   the tail to invert.
#' @param stage Last stage to analyze.
#' @param userFunctionCallEnabled Whether to validate the direction supplied by a public
#'   caller.
#'
#' @return A StageResultsGeneral object with results through the selected stage.
#'
#' @noRd
#'
.getStageResultsGeneral <- function(
        ...,
        design,
        dataInput,
        thetaH0 = C_THETA_H0_GENERAL_DEFAULT,
        directionUpper = NA,
        stage = NA_integer_,
        userFunctionCallEnabled = FALSE) {
    .assertIsDatasetGeneral(dataInput)
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design, stage = stage)
    if (isTRUE(userFunctionCallEnabled)) {
        directionUpper <- .assertIsValidDirectionUpper(
            directionUpper, 
            design = design,
            objectType = "analysis", 
            userFunctionCallEnabled = TRUE,
            default = C_DIRECTION_UPPER_DEFAULT
        )
    }
    thetaH0 <- .getDefaultThetaH0(dataInput, thetaH0)

    estimates <- dataInput$getEstimatesUpTo(stage)
    standardErrors <- dataInput$getStandardErrorsUpTo(stage)
    degreesOfFreedom <- dataInput$getDegreesOfFreedomUpTo(stage)

    testStatistics <- (estimates - thetaH0) / standardErrors
    pValues <- stats::pt(
        testStatistics, 
        df = degreesOfFreedom, 
        lower.tail = isFALSE(directionUpper)
    )

    informations <- 1 / standardErrors^2
    overallInformations <- cumsum(informations)
    overallEstimates <- cumsum(informations * estimates) / overallInformations
    overallStandardErrors <- 1 / sqrt(overallInformations)
    overallDegreesOfFreedom <- overallInformations^2 /
        cumsum(informations^2 / degreesOfFreedom)
    overallTestStatistics <- (overallEstimates - thetaH0) / overallStandardErrors
    overallPValues <- stats::pt(
        overallTestStatistics,
        df = overallDegreesOfFreedom, 
        lower.tail = isFALSE(directionUpper)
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

#'
#' @title
#' Evaluate a Statistic for Repeated Interval Inversion
#'
#' @description
#' Evaluates the design-specific statistic at a candidate null effect. For a group sequential
#' design the cumulative p-value is converted to the normal quantile scale.
#'
#' @param design Trial design.
#' @param dataInput DatasetGeneral containing the observed stages.
#' @param stage Look at which to evaluate the statistic.
#' @param theta Candidate effect.
#' @param directionUpper Whether to evaluate the upper tail.
#' @param parameterName Optional stage-result field overriding the design-specific statistic.
#'
#' @return The statistic at the specified look.
#'
#' @noRd
#'
.getGeneralRepeatedConfidenceIntervalStatistic <- function(
        design,
        dataInput,
        stage,
        theta,
        directionUpper,
        parameterName = NULL) {
    stageResults <- .getStageResultsGeneral(
        design = design,
        dataInput = dataInput,
        stage = stage,
        thetaH0 = theta,
        directionUpper = directionUpper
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

#'
#' @title
#' Invert a Repeated Confidence Boundary for General Estimates
#'
#' @description
#' Searches for the candidate effect at which the selected statistic equals the target
#' boundary.
#'
#' @param design Trial design.
#' @param dataInput DatasetGeneral containing the observed stages.
#' @param stage Look at which to invert the statistic.
#' @param directionUpper Whether to evaluate the upper tail.
#' @param target Boundary on the scale of the selected statistic.
#' @param tolerance Numerical root-finding tolerance.
#' @param parameterName Optional stage-result field overriding the design-specific statistic.
#'
#' @return An effect estimate at the boundary, or NA if the search cannot bracket a root.
#'
#' @noRd
#'
.getGeneralRepeatedConfidenceIntervalRoot <- function(
        design,
        dataInput,
        stage,
        directionUpper,
        target,
        tolerance,
        parameterName = NULL) {
    objective <- function(theta) {
        .getGeneralRepeatedConfidenceIntervalStatistic(
            design = design,
            dataInput = dataInput,
            stage = stage,
            theta = theta,
            directionUpper = directionUpper,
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

#'
#' @title
#' Calculate Repeated Confidence Intervals for General Estimates
#'
#' @description
#' Inverts opposite tails at each analyzed look and applies the binding futility correction
#' when applicable.
#'
#' @param design Trial design.
#' @param dataInput DatasetGeneral containing the observed stages.
#' @param ... Optional arguments including the last stage to analyze.
#' @param directionUpper Direction of the alternative for the futility correction.
#' @param tolerance Numerical root-finding tolerance.
#'
#' @return A two-row matrix of lower and upper limits, with one column per planned look.
#'
#' @noRd
#'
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
                directionUpper = correctionDirectionUpper,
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

#'
#' @title
#' Analyze a Dataset of General Estimates
#'
#' @description
#' Combines stage results, test decisions and repeated intervals. For a multistage group
#' sequential design, final inference uses the stopping look.
#'
#' @param ... Optional arguments including the last stage to analyze.
#' @param design Trial design.
#' @param dataInput DatasetGeneral containing stage estimates and standard errors.
#' @param directionUpper Direction of the alternative.
#' @param thetaH0 Effect under the null hypothesis.
#' @param nPlanned Planned sample size from the common analysis interface, inapplicable to
#'   general estimates.
#' @param allocationRatioPlanned Planned allocation ratio from the common analysis interface,
#'   inapplicable to general estimates.
#' @param tolerance Numerical root-finding tolerance.
#'
#' @return The analysis results object for the supplied design.
#'
#' @noRd
#'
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
        final <- .getFinalConfidenceIntervalGeneral(
            stageResults, 
            tolerance = tolerance, 
            finalStage = finalStage,
            repeatedConfidenceIntervals = repeatedConfidenceIntervals
        )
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

#'
#' @title
#' Calculate Final Inference for General Estimates
#'
#' @description
#' For multistage group sequential designs, calculates final bounds and a median unbiased
#' estimate at the stopping look. At a first-look stop, or for a design without early
#' efficacy or binding futility, uses the cumulative estimate and its t interval. Otherwise
#' inverts stage-wise ordering probabilities. Other designs use the selected repeated
#' interval and its midpoint.
#'
#' @param stageResults StageResultsGeneral object for the observed looks.
#' @param tolerance Numerical root-finding tolerance.
#' @param finalStage Optional stopping look. NA indicates that final inference is unavailable.
#' @param repeatedConfidenceIntervals Optional precomputed matrix of repeated confidence
#'   limits.
#'
#' @return A list containing finalStage, medianUnbiased and finalConfidenceInterval on the
#'   effect scale.
#'
#' @noRd
#'
.getFinalConfidenceIntervalGeneral <- function(
        stageResults, 
        tolerance, 
        finalStage = NULL, 
        repeatedConfidenceIntervals = NULL) {
    design <- stageResults$.design
    if (!.isTrialDesignGroupSequential(design) || design$kMax == 1) {
        if (is.null(repeatedConfidenceIntervals)) {
            repeatedConfidenceIntervals <- .getRepeatedConfidenceIntervalsGeneral(
                design, 
                dataInput = stageResults$getDataInput(), 
                stage = stageResults$stage,
                directionUpper = stageResults$directionUpper, 
                tolerance = tolerance
            )
        }
        if (is.null(finalStage)) {
            finalStage <- stageResults$stage
        }
        bounds <- repeatedConfidenceIntervals[, finalStage]
        return(list(finalStage = finalStage, medianUnbiased = mean(bounds), finalConfidenceInterval = bounds))
    }

    if (is.null(finalStage)) {
        finalStage <- getFinalPValue(stageResults, showWarnings = FALSE)$finalStage
    }
    standardError <- stageResults$overallStandardErrors[finalStage]
    if (is.na(finalStage)) {
        medianUnbiased <- NA_real_
        finalConfidenceInterval <- rep(NA_real_, 2)
    } else if (finalStage == 1 || (.isNoEarlyEfficacy(design) && !design$bindingFutility)) {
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
