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

#' @include f_logger.R
NULL

#'
#' @title
#' Validate General Estimates Against the Design
#'
#' @description
#' Checks that a multiple-look design receives cumulative or independent
#' stage-wise estimates as required. A supported single-look design accepts
#' either form.
#'
#' @param design The trial design.
#' @param dataInput The general-estimates dataset.
#' @param functionName The public caller to identify in a dataset mismatch error.
#'
#' @return Invisibly returns `NULL` when the dataset is compatible.
#'
#' @noRd
#'
.assertGeneralInputMatchesDesign <- function(design, dataInput, functionName) {
    if (!.isTrialDesignFixed(design) && !.isTrialDesignInverseNormalOrGroupSequential(design) &&
            !.isTrialDesignFisher(design)) {
        .stopWithWrongDesignMessage(design, inclusiveConditionalDunnett = FALSE)
    }
    if (design$kMax == 1) {
        return(invisible())
    }
    cumulativeInput <- dataInput$.inputType == "overall"
    if (.isTrialDesignGroupSequential(design) && !cumulativeInput) {
        requiredInputs <- "cumulative estimates (cumEst, cumSe, optional cumDf)"
    } else if ((.isTrialDesignInverseNormal(design) || .isTrialDesignFisher(design)) && cumulativeInput) {
        requiredInputs <- "stage-wise estimates (est, se, optional df)"
    } else {
        return(invisible())
    }
    stopConflictingArguments("a ", .getClassName(design), " design requires ", requiredInputs,
        functionName = functionName,
        parameter = "dataInput",
        value = dataInput,
        relatedParameter = "design",
        relatedValue = design,
        constraint = paste("supply", requiredInputs, "for this design"),
        diagnosticId = "analysis.general_input_type_matches_design",
        context = list(inputType = dataInput$.inputType)
    )
}

#'
#' @title
#' Validate the Reference Distribution for General Estimates
#'
#' @description
#' Checks that a requested t reference has finite degrees of freedom at each analyzed look.
#'
#' @param dataInput The general-estimates dataset.
#' @param stage The last analyzed look.
#' @param normalApproximation Whether to use the normal reference, or `NULL` for automatic selection.
#' @param functionName The public function requesting the analysis.
#'
#' @noRd
#'
.assertGeneralNormalApproximation <- function(dataInput, stage, normalApproximation, functionName) {
    if (is.null(normalApproximation)) {
        return(invisible(NULL))
    }
    .assertIsSingleLogical(normalApproximation, "normalApproximation")
    if (!normalApproximation) {
        degreesOfFreedom <- dataInput$getDegreesOfFreedomUpTo(stage)
        missingLooks <- which(!is.finite(degreesOfFreedom))
        if (length(missingLooks) > 0) {
            parameter <- ifelse(dataInput$.inputType == "overall", "cumDf", "df")
            stopIncompleteArguments(
                "'normalApproximation = FALSE' requires finite degrees of freedom in ",
                .pQuote(parameter), " at every analyzed look",
                functionName = functionName,
                parameter = parameter,
                value = degreesOfFreedom,
                constraint = "finite degrees of freedom at every analyzed look",
                relatedParameter = "normalApproximation",
                relatedValue = normalApproximation,
                missingParameters = parameter,
                definedParameters = "normalApproximation",
                diagnosticId = "analysis.general_t_reference_requires_df",
                context = list(looksWithoutFiniteDegreesOfFreedom = missingLooks)
            )
        }
    }
}

#'
#' @title
#' Calculate Stage Results for General Estimates
#'
#' @description
#' Computes test statistics and tail probabilities from the supplied estimates,
#' standard errors, and degrees of freedom. Combines independent stage-wise
#' p-values and uses the supplied cumulative values directly when available.
#'
#' @param ... Additional arguments used to resolve the analysis stage.
#' @param design The trial design.
#' @param dataInput The general-estimates dataset.
#' @param thetaH0 The null effect on the scale of the supplied estimates.
#' @param directionUpper Whether the alternative is in the upper direction.
#' @param stage The last observed look to include.
#' @param normalApproximation Whether to use the normal reference, or `NULL` for automatic selection.
#' @param userFunctionCallEnabled Whether to validate a user-supplied direction.
#'   Internal confidence interval calculations evaluate each tail explicitly.
#'
#' @return A `StageResultsGeneral` object with results for the supplied input
#'   form through the requested look.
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
        userFunctionCallEnabled = FALSE,
        normalApproximation = C_NORMAL_APPROXIMATION_GENERAL_DEFAULT) {
    .assertIsDatasetGeneral(dataInput)
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design, stage = stage)
    if (userFunctionCallEnabled) {
        .assertGeneralNormalApproximation(dataInput, stage, normalApproximation, "getStageResults")
        directionUpper <- .assertIsValidDirectionUpper(directionUpper, design,
            objectType = "analysis", userFunctionCallEnabled = TRUE,
            default = C_DIRECTION_UPPER_DEFAULT
        )
    }
    thetaH0 <- .getDefaultThetaH0(dataInput, thetaH0)

    estimates <- dataInput$getEstimatesUpTo(stage)
    standardErrors <- dataInput$getStandardErrorsUpTo(stage)
    degreesOfFreedom <- dataInput$getDegreesOfFreedomUpTo(stage)

    if (isTRUE(normalApproximation)) {
        degreesOfFreedom[] <- Inf
    }

    testStatistics <- (estimates - thetaH0) / standardErrors
    pValues <- .getContinuousOutcomePValues(testStatistics, degreesOfFreedom, directionUpper)

    overall <- list()
    if (dataInput$.inputType == "overall") {
        overall <- list(
            estimates = estimates,
            standardErrors = standardErrors,
            degreesOfFreedom = degreesOfFreedom,
            testStatistics = testStatistics,
            pValues = pValues
        )
        # At the first look, the cumulative and stage-wise results coincide.
        testStatistics <- testStatistics[1]
        pValues <- pValues[1]
    }

    combination <- .getStageCombinationStatistics(design, length(pValues), pValues)
    if (dataInput$.inputType == "stagewise") {
        overall$standardErrors <- dataInput$cumulativeStandardErrors[seq_len(stage)]
    }

    return(StageResultsGeneral$new(
        design = design,
        dataInput = dataInput,
        stage = as.integer(stage),
        pValues = .fillWithNAs(pValues, design$kMax),
        testStatistics = .fillWithNAs(testStatistics, design$kMax),
        effectSizes = .fillWithNAs(overall$estimates, design$kMax),
        overallPValues = .fillWithNAs(overall$pValues, design$kMax),
        overallTestStatistics = .fillWithNAs(overall$testStatistics, design$kMax),
        overallEstimates = .fillWithNAs(overall$estimates, design$kMax),
        overallStandardErrors = overall$standardErrors,
        overallDegreesOfFreedom = .fillWithNAs(overall$degreesOfFreedom, design$kMax),
        combInverseNormal = combination$combInverseNormal,
        combFisher = combination$combFisher,
        weightsInverseNormal = combination$weightsInverseNormal,
        weightsFisher = combination$weightsFisher,
        thetaH0 = thetaH0,
        directionUpper = directionUpper
    ))
}

#'
#' @title
#' Find a Repeated Confidence Limit for General Estimates
#'
#' @description
#' Inverts a design boundary on the scale of the supplied estimates. Uses the
#' reference-distribution quantile for fixed and group sequential designs and
#' root finding for combination designs.
#'
#' @param design The trial design.
#' @param dataInput The general-estimates dataset.
#' @param stage The look at which to invert the boundary.
#' @param directionUpper Whether to evaluate the upper tail.
#' @param target The efficacy or binding futility boundary.
#' @param tolerance The numerical tolerance for root finding.
#' @param normalApproximation Whether to use the normal reference, or `NULL` for automatic selection.
#' @param parameterName The stage-result field to compare with the boundary
#'   when evaluating a combination design.
#'
#' @return The confidence limit or futility correction, or `NA` if the
#'   numerical root cannot be bracketed.
#'
#' @details
#' For combination designs, the local `objective()` evaluates the selected
#' statistic at a candidate effect and subtracts the target boundary.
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
        parameterName,
        normalApproximation = C_NORMAL_APPROXIMATION_GENERAL_DEFAULT) {
    if (.isTrialDesignGroupSequential(design) || .isTrialDesignFixed(design)) {
        estimate <- dataInput$getEstimate(stage)
        standardError <- dataInput$getStandardError(stage)
        degreesOfFreedom <- dataInput$getDegreesOfFreedom(stage = stage)
        if (isTRUE(normalApproximation)) {
            degreesOfFreedom <- Inf
        }
        quantile <- stats::qt(stats::pnorm(target, lower.tail = FALSE), df = degreesOfFreedom, lower.tail = FALSE)
        directionSign <- ifelse(isFALSE(directionUpper), -1, 1)
        return(estimate - directionSign * standardError * quantile)
    }

    objective <- function(theta) {
        stageResults <- .getStageResultsGeneral(
            design = design,
            dataInput = dataInput,
            stage = stage,
            thetaH0 = theta,
            directionUpper = directionUpper,
            normalApproximation = normalApproximation
        )
        return(stageResults[[parameterName]][stage] - target)
    }

    estimates <- dataInput$getEstimatesUpTo(stage)
    scale <- max(dataInput$getStandardErrorsUpTo(stage), na.rm = TRUE)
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
#' Assemble Analysis Results for General Estimates
#'
#' @description
#' Calculates test actions, repeated inference, and, when available, final
#' inference at the stopping look for a general-estimates dataset.
#'
#' @param ... Additional arguments used to resolve the analysis stage.
#' @param design The trial design.
#' @param dataInput The general-estimates dataset.
#' @param directionUpper Whether the alternative is in the upper direction.
#' @param thetaH0 The null effect on the scale of the supplied estimates.
#' @param normalApproximation Whether to use the normal reference, or `NULL` for automatic selection.
#' @param nPlanned Accepted for compatibility; sample sizes alone do not specify information.
#' @param plannedCumSe Expected cumulative standard errors for all remaining looks,
#'   in chronological order, or `NULL` to omit conditional power.
#' @param plannedSe Expected independent stage standard errors for all remaining
#'   inverse normal stages, or `NULL` to omit a stage-wise plan.
#' @param thetaH1 Optional assumed effect for conditional power. Defaults to the
#'   current cumulative estimate for group sequential analyses or the inverse-variance
#'   pooled stage estimate for inverse normal analyses.
#' @param allocationRatioPlanned Accepted by the analysis dispatcher for other endpoints.
#' @param tolerance The numerical tolerance for inference calculations.
#'
#' @return The analysis result for the design, containing `StageResultsGeneral`.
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
        plannedCumSe = NULL,
        plannedSe = NULL,
        thetaH1 = NA_real_,
        allocationRatioPlanned = C_ALLOCATION_RATIO_DEFAULT,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT,
        normalApproximation = C_NORMAL_APPROXIMATION_GENERAL_DEFAULT) {
    .assertIsDatasetGeneral(dataInput)
    .assertIsValidTolerance(tolerance)
    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design)
    .assertGeneralNormalApproximation(dataInput, stage, normalApproximation, "getAnalysisResults")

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
        directionUpper = directionUpper,
        normalApproximation = normalApproximation
    )
    results$.setStageResults(stageResults)
    .setValueAndParameterType(results, "thetaH0", thetaH0, C_THETA_H0_GENERAL_DEFAULT)
    .setValueAndParameterType(results, "directionUpper", directionUpper, C_DIRECTION_UPPER_DEFAULT)

    results$testActions <- getTestActions(stageResults = stageResults)
    results$.setParameterType("testActions", C_PARAM_GENERATED)
    if (.isConditionalPowerEnabled(nPlanned)) {
        warnArgumentIgnored("'nPlanned' is ignored for general estimates; use 'plannedCumSe' or 'plannedSe' to specify future information",
            parameter = "nPlanned", value = nPlanned,
            diagnosticId = "analysis.general_sample_size_requires_information"
        )
    }

    if (design$kMax > 1) {
        results$conditionalRejectionProbabilities <-
            getConditionalRejectionProbabilities(stageResults = stageResults)
        results$.setParameterType("conditionalRejectionProbabilities", C_PARAM_GENERATED)
    } else {
        results$.setParameterType("nPlanned", C_PARAM_NOT_APPLICABLE)
        results$.setParameterType("conditionalRejectionProbabilities", C_PARAM_NOT_APPLICABLE)
    }

    repeatedConfidenceIntervals <- .getRepeatedConfidenceIntervalsContinuous(
        design = design,
        dataInput = dataInput,
        stage = stage,
        directionUpper = directionUpper,
        tolerance = tolerance,
        normalApproximation = normalApproximation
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

        finalInference <- .getFinalConfidenceIntervalGeneral(
            stageResults, tolerance, finalStage = finalPValue$finalStage, normalApproximation = normalApproximation
        )
        finalStage <- finalInference$finalStage
        results$finalConfidenceIntervalLowerBounds <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = finalInference$finalConfidenceInterval[1],
            finalStage = finalStage
        )
        results$finalConfidenceIntervalUpperBounds <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = finalInference$finalConfidenceInterval[2],
            finalStage = finalStage
        )
        results$medianUnbiasedEstimates <- .getVectorWithFinalValueAtFinalStage(
            kMax = design$kMax,
            finalValue = finalInference$medianUnbiased,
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
            "equalVariances", "assumedStDev", "thetaH1",
            "nPlanned", "allocationRatioPlanned", "conditionalPower")) {
        results$.setParameterType(parameterName, C_PARAM_NOT_APPLICABLE)
    }

    if (is.null(normalApproximation)) {
        results$.setParameterType("normalApproximation", C_PARAM_NOT_APPLICABLE)
    } else {
        results$normalApproximation <- normalApproximation
        results$.setParameterType("normalApproximation", C_PARAM_USER_DEFINED)
    }

    if (!is.null(plannedCumSe) || !is.null(plannedSe)) {
        .setConditionalPowerGeneral(results, plannedCumSe, thetaH1, plannedSe)
    }

    return(results)
}

#'
#' @title
#' Set Conditional Power from Planned General-Estimate Standard Errors
#'
#' @description
#' Validates cumulative or stage-wise future standard errors, derives independent
#' information increments, and uses the shared inverse normal or group sequential
#' conditional-power calculation with the existing design weights. The optional
#' assumed effect defaults to the current cumulative estimate or, for stage-wise
#' inputs, the inverse-variance pooled estimate through the analyzed stage. Pooling
#' uses scaled weights to avoid overflow and sets the default parameter type; it
#' does not generate overall observed results or replace the stage-wise tests.
#'
#' @param results A general-estimates analysis result.
#' @param plannedCumSe Expected cumulative standard errors for remaining looks.
#' @param thetaH1 Optional assumed effect, or `NA` to use the endpoint default.
#' @param plannedSe Expected independent standard errors for remaining stages.
#'
#' @return Invisibly returns the updated result.
#'
#' @noRd
#'
.setConditionalPowerGeneral <- function(results, plannedCumSe = NULL, thetaH1 = NA_real_, plannedSe = NULL) {
    design <- results$.design
    stageResults <- results$.stageResults
    stage <- stageResults$stage
    functionName <- "getAnalysisResults"
    if (!is.null(plannedCumSe) && !is.null(plannedSe)) {
        stopConflictingArguments("Supply either 'plannedCumSe' or 'plannedSe', not both",
            functionName = functionName,
            parameter = "plannedSe", value = plannedSe,
            relatedParameter = "plannedCumSe", relatedValue = plannedCumSe,
            constraint = "one future standard-error plan matching the design",
            diagnosticId = "analysis.general_planned_se_forms_exclusive"
        )
    }
    if (!is.null(plannedSe)) {
        parameterName <- "plannedSe"
        plan <- plannedSe
        supportedDesign <- .isTrialDesignInverseNormal(design)
        requiredDesign <- "inverse normal"
        diagnosticPrefix <- "analysis.planned_stage_se_"
    } else {
        parameterName <- "plannedCumSe"
        plan <- plannedCumSe
        supportedDesign <- .isTrialDesignGroupSequential(design)
        requiredDesign <- "group sequential"
        diagnosticPrefix <- "analysis.planned_cumulative_se_"
    }
    if (!supportedDesign || design$kMax == 1 || stage == design$kMax) {
        stopIllegalArgument("'", parameterName, "' requires a ", requiredDesign, " design with remaining looks",
            functionName = functionName,
            parameter = parameterName, value = plan,
            constraint = paste("a multiple-look", requiredDesign, "design with at least one future look"),
            relatedParameter = "design", relatedValue = design,
            diagnosticId = paste0(diagnosticPrefix, "supported_design"),
            context = list(stage = stage)
        )
    }
    if (!is.numeric(plan) || !is.null(dim(plan)) ||
            anyNA(plan) || any(!is.finite(plan)) || any(plan <= 0)) {
        stopIllegalArgument("'", parameterName, "' must be a vector of positive finite standard errors",
            functionName = functionName,
            parameter = parameterName, value = plan,
            constraint = "a numeric vector of positive finite values without missing entries",
            diagnosticId = paste0(diagnosticPrefix, "positive_finite")
        )
    }
    if (length(plan) != design$kMax - stage) {
        stopArgumentLengthOutOfBounds("Supply one planned ",
            if (is.null(plannedSe)) {
                "cumulative standard error"
            } else {
                "stage-wise standard error"
            }, " per remaining look",
            functionName = functionName,
            parameter = parameterName, value = plan,
            constraint = "one standard error per remaining look",
            expectedLength = design$kMax - stage, actualLength = length(plan),
            diagnosticId = paste0(diagnosticPrefix, "length"),
            context = list(stage = stage, kMax = design$kMax)
        )
    }
    if (!is.null(plannedSe)) {
        informationPlanned <- 1 / plannedSe^2
        if (any(!is.finite(informationPlanned)) || any(informationPlanned <= 0)) {
            stopIllegalArgument("'plannedSe' must define positive finite information for every future stage",
                functionName = functionName,
                parameter = "plannedSe", value = plannedSe,
                constraint = "positive finite inverse squared standard errors",
                diagnosticId = "analysis.planned_stage_se_finite_information",
                context = list(informationIncrements = informationPlanned)
            )
        }
    } else {
        observedSe <- stageResults$overallStandardErrors[stage]
        informationPlanned <- diff(1 / c(observedSe, plannedCumSe)^2)
        if (any(!is.finite(informationPlanned)) || any(informationPlanned <= 0)) {
            stopIllegalArgument("Planned cumulative standard errors must decrease strictly from the current observed standard error",
                functionName = functionName,
                parameter = "plannedCumSe", value = plannedCumSe,
                constraint = "strictly increasing finite information from the current observed look",
                relatedParameter = "cumSe", relatedValue = observedSe,
                diagnosticId = "analysis.planned_cumulative_se_increasing_information",
                context = list(stage = stage, informationIncrements = informationPlanned)
            )
        }
    }
    .assertIsSingleNumber(thetaH1, "thetaH1", naAllowed = TRUE)
    if (is.na(thetaH1)) {
        if (!is.null(plannedSe)) {
            standardErrors <- results$.dataInput$getStandardErrorsUpTo(stage)
            weights <- (min(standardErrors) / standardErrors)^2
            thetaH1 <- sum(results$.dataInput$getEstimatesUpTo(stage) * (weights / sum(weights)))
            results$.setParameterType("thetaH1", C_PARAM_DEFAULT_VALUE)
        } else {
            thetaH1 <- stageResults$overallEstimates[stage]
            results$.setParameterType("thetaH1", C_PARAM_GENERATED)
        }
    } else {
        results$.setParameterType("thetaH1", C_PARAM_USER_DEFINED)
    }
    results$thetaH1 <- thetaH1
    results[[parameterName]] <- c(rep(NA_real_, stage), plan)
    results$.setParameterType(parameterName, C_PARAM_USER_DEFINED)
    drift <- thetaH1 - stageResults$thetaH0
    if (isFALSE(stageResults$directionUpper)) {
        drift <- -drift
    }
    results$conditionalPower <- .getConditionalPowerInverseNormalOrGroupSequential(
        stageResults = stageResults, stage = stage,
        informationPlanned = informationPlanned, thetaH1 = drift
    )
    results$.setParameterType("conditionalPower", C_PARAM_GENERATED)
    return(invisible(results))
}

#'
#' @title
#' Calculate Final Confidence Limits for General Estimates
#'
#' @description
#' Calculates final confidence limits and the median-unbiased estimate on
#' the effect scale at the actual stopping look.
#'
#' @param stageResults The observed `StageResultsGeneral` object.
#' @param tolerance The numerical tolerance for root finding.
#' @param normalApproximation Whether to use the normal reference, or `NULL` for automatic selection.
#' @param finalStage The stopping look when already known. Use `NULL` to infer
#'   it from the stage results or `NA` when a multi-look trial is still continuing.
#'
#' @return A list containing `finalStage`, `medianUnbiased`, and the two
#'   limits in `finalConfidenceInterval`.
#'
#' @details
#' At a first-look stop the limits use the reference distribution of the
#' supplied estimate. For later group sequential and inverse normal stops
#' with early stopping rules, the helper uses stage-wise ordering and converts
#' the roots to effect units. Inverse normal ordering requires finite stage
#' degrees of freedom and uses the one-sample means shifts with stage sizes
#' equal to degrees of freedom plus one. With early efficacy stopping and
#' binding futility both disabled,
#' inverse normal final limits equal the terminal repeated limits and the point
#' estimate inverts the zero combination statistic. Final limits and the point
#' estimate are unavailable for Fisher stops after look one.
#'
#' @noRd
#'
.getFinalConfidenceIntervalGeneral <- function(
        stageResults, tolerance, finalStage = NULL, normalApproximation = C_NORMAL_APPROXIMATION_GENERAL_DEFAULT) {
    design <- stageResults$.design
    if (design$kMax == 1) {
        finalStage <- 1L
    } else if (is.null(finalStage)) {
        finalStage <- getFinalPValue(stageResults, showWarnings = FALSE)$finalStage
    }

    medianUnbiased <- NA_real_
    finalConfidenceInterval <- rep(NA_real_, 2)
    dataInput <- stageResults$getDataInput()
    hasFinalInference <- !is.na(finalStage) && (
        design$kMax == 1 || !.isTrialDesignInverseNormal(design) ||
            all(is.finite(dataInput$getDegreesOfFreedomUpTo(finalStage)))
        )
    if (hasFinalInference) {
        groupSequential <- .isTrialDesignGroupSequential(design)
        noEarlyStopping <- .isTrialDesignInverseNormalOrGroupSequential(design) &&
            .isNoEarlyEfficacy(design) && !design$bindingFutility
        if (finalStage == 1 || (groupSequential && noEarlyStopping)) {
            medianUnbiased <- dataInput$getEstimate(finalStage)
            degreesOfFreedom <- dataInput$getDegreesOfFreedom(stage = finalStage)
            if (isTRUE(normalApproximation)) {
                degreesOfFreedom <- Inf
            }
            criticalValue <- stats::qt(design$alpha / design$sided, df = degreesOfFreedom, lower.tail = FALSE)
            finalConfidenceInterval <- medianUnbiased + c(-1, 1) * criticalValue * dataInput$getStandardError(finalStage)
        } else if (.isTrialDesignInverseNormal(design) && noEarlyStopping) {
            limits <- .getRepeatedConfidenceIntervalsContinuous(
                design = design, dataInput = dataInput, stage = finalStage,
                directionUpper = stageResults$directionUpper,
                tolerance = tolerance,
                normalApproximation = normalApproximation
            )
            finalConfidenceInterval <- limits[, finalStage]
            medianUnbiased <- .getGeneralRepeatedConfidenceIntervalRoot(
                design, dataInput, finalStage, TRUE, 0, tolerance, "combInverseNormal", normalApproximation
            )
        } else if (!.isTrialDesignFisher(design)) {
            parameterName <- ifelse(groupSequential, "overallPValues", "combInverseNormal")
            directionSign <- ifelse(isFALSE(stageResults$directionUpper), -1, 1)
            effects <- .getStageWiseConfidenceLimits(design, stageResults, finalStage, parameterName, tolerance)
            effectScale <- stageResults$overallStandardErrors[finalStage]
            if (!groupSequential) {
                looks <- seq_len(finalStage)
                weights <- stageResults$weightsInverseNormal[looks]
                sampleSizes <- dataInput$getDegreesOfFreedomUpTo(finalStage) + 1
                shift <- .getInverseNormalMeansShift(weights, sqrt(sampleSizes))
                sigma <- if (is.na(effectScale)) {
                    sum(weights * sqrt(sampleSizes)) /
                        sum(weights / dataInput$getStandardErrorsUpTo(finalStage))
                } else {
                    effectScale * sqrt(sum(sampleSizes))
                }
                effectScale <- sigma / shift[finalStage]
            }
            effects <- stageResults$thetaH0 + directionSign * effects * effectScale
            medianUnbiased <- effects[2]
            finalConfidenceInterval <- effects[c(1, 3)]
            if (directionSign < 0) {
                finalConfidenceInterval <- rev(finalConfidenceInterval)
            }
        }
    }

    return(list(
        finalStage = finalStage,
        medianUnbiased = medianUnbiased,
        finalConfidenceInterval = finalConfidenceInterval
    ))
}
