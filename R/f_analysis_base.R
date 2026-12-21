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

#' @include f_core_utilities.R
#' @include f_logger.R
#' @include f_object_r_code.R
NULL

.getConditionalPowerFutilityBounds <- function(design, stages) {
    .assertAnalysisFutilityPlanAvailable(design, "getConditionalPower", "getStageResults")
    return(.getFutilityBounds(design, stages))
}

.getTestActionFutilityBound <- function(design, stage) {
    .assertAnalysisFutilityPlanAvailable(design, "getTestActions", "getStageResults")
    return(.getFutilityBounds(design, stage))
}

.assertAnalysisFutilityPlanAvailable <- function(design, functionName, entryPoint = functionName) {
    if (.isPlanDependentFutilityDesign(design)) {
        stopIllegalArgument("Futility bounds on the '", design$futilityBoundsScale,
            "' scale require plan-specific Z boundaries. Pass the corresponding trial design plan as 'design' in ",
            entryPoint, "().",
            functionName = functionName, parameter = "futilityBoundsScale", value = design$futilityBoundsScale,
            constraint = "operative interim Z boundaries from the corresponding plan",
            diagnosticId = "analysis.futility_plan_required")
    }
}

.getAnalysisPlanContext <- function(designPlan, dataInput, scenario, options, functionName) {
    .assertIsDataset(dataInput)
    means <- .isTrialDesignPlanMeans(designPlan)
    rates <- .isTrialDesignPlanRates(designPlan)
    compatible <- (means && dataInput$isDatasetMeans() && !isTRUE(designPlan$meanRatio)) ||
        (rates && dataInput$isDatasetRates() && !isTRUE(designPlan$riskRatio)) ||
        (.isTrialDesignPlanSurvival(designPlan) && dataInput$isDatasetSurvival())
    if (!compatible || .isMultiArmDataset(dataInput) || .isEnrichmentDataset(dataInput) ||
            ((means || rates) && designPlan$groups != dataInput$getNumberOfGroups())) {
        stopConflictingArguments("The plan and analysis data must use the same supported endpoint, effect and groups.",
            functionName = functionName, parameter = "design", value = class(designPlan),
            relatedParameter = "dataInput", relatedValue = class(dataInput),
            constraint = "matching single-hypothesis endpoint and groups",
            diagnosticId = "analysis.plan_endpoint_mismatch")
    }

    planned <- list(thetaH0 = designPlan$thetaH0)
    if (means || rates) {
        planned$normalApproximation <- designPlan$normalApproximation
    }
    if (means && designPlan$groups == 2 && !designPlan$normalApproximation) {
        planned$equalVariances <- !.usesWelchDegreesOfFreedom(designPlan)
    }
    for (name in names(planned)) {
        supplied <- options[[name]]
        if (!is.null(supplied) && !identical(supplied, NA) && !identical(supplied, NA_real_) &&
                !isTRUE(all.equal(supplied, planned[[name]]))) {
            stopConflictingArguments("The analysis value of '", name, "' must match the supplied plan.",
                functionName = functionName, parameter = name, value = supplied,
                relatedParameter = "design", relatedValue = planned[[name]],
                constraint = "same analysis and planning hypothesis and test",
                diagnosticId = "analysis.plan_parameter_mismatch")
        }
        options[[name]] <- planned[[name]]
    }

    design <- designPlan$.design$clone(deep = TRUE)
    direction <- .getDirectionUpper(designPlan)
    bounds <- NULL
    if (.hasPlannedFutilityBounds(designPlan)) {
        bounds <- .getPlanFutilityZValues(designPlan, seq_len(design$kMax - 1L))
    } else if (isTRUE(design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES)) {
        stopIllegalArgument("The supplied plan has no calculated interim Z boundaries for the '",
            design$futilityBoundsScale, "' scale.",
            functionName = functionName, parameter = "design", value = class(designPlan),
            constraint = "plan with generated futilityBoundsZValueScale",
            context = list(futilityBoundsScale = design$futilityBoundsScale),
            diagnosticId = "analysis.plan_futility_unavailable")
    }
    scenarios <- max(1L, NCOL(bounds), length(direction), length(designPlan$overallReject),
        length(designPlan$maxNumberOfSubjects))
    if (is.null(scenario)) {
        if (length(unique(direction)) > 1L || (!is.null(bounds) && any(bounds != bounds[, 1L]))) {
            stopMissingArgument("Specify 'scenario' to select the plan's interim Z boundaries.",
                functionName = functionName, parameter = "scenario",
                constraint = "explicit scenario for distinct planned boundaries or directions",
                context = list(numberOfScenarios = scenarios), diagnosticId = "analysis.futility_scenario_required")
        }
        scenario <- 1L
    }
    .assertIsSingleInteger(scenario, "scenario", validateType = FALSE)
    .assertIsInClosedInterval(scenario, "scenario", lower = 1, upper = scenarios)
    design$directionUpper <- rep_len(direction, scenarios)[scenario]
    if (!is.null(bounds)) {
        column <- if (ncol(bounds) == 1L) {
            1L
        } else {
            scenario
        }
        .setPowerFutilityScenario(design, bounds[, column])
        design$.setParameterType("futilityBoundsZValue", C_PARAM_DERIVED)
    }
    return(list(design = design, options = options))
}

#'
#' @title
#' Resolve the Design and Dataset for Analysis
#'
#' @description
#' Resolves an explicitly supplied design, a design attached to the dataset,
#' a supported trial design plan, or the default analysis design. Checks that a general-estimates dataset
#' uses the form required by the resolved design.
#'
#' @param ... Optional arguments used to resolve the default design.
#' @param design A trial design or a dataset supplied as the first argument.
#' @param dataInput The dataset when supplied separately.
#' @param scenario The selected plan scenario.
#' @param analysisFunction The caller that supports trial design plans.
#' @param planThetaH0 The null effect supplied by the caller, when applicable.
#' @param functionName The public caller to identify in a dataset mismatch error.
#'
#' @return A list containing the design a deep copy of the dataset, and analysis options.
#'
#' @noRd
#'
.getDesignAndDataInput <- function(
        ...,
        design,
        dataInput,
        scenario = NULL,
        analysisFunction = NULL,
        planThetaH0 = NULL,
        functionName = analysisFunction) {
    if (missing(design) && missing(dataInput)) {
        stopMissingArgument(sQuote("dataInput"), " must be specified",
            functionName = ".getDesignAndDataInput",
            parameter = "dataInput",
            constraint = "an analysis dataset must be supplied",
            diagnosticId = "analysis.data_input_required"
        )
    }

    if (missing(dataInput) && !missing(design) && inherits(design, "Dataset")) {
        dataInput <- design
        if (!is.null(dataInput$.design) && inherits(dataInput$.design, "TrialDesign")) {
            design <- dataInput$.design
        } else {
            design <- .getDefaultDesign(..., type = "analysis")
        }
    } else if (!missing(dataInput) && missing(design)) {
        if (!is.null(dataInput$.design) && inherits(dataInput$.design, "TrialDesign")) {
            design <- dataInput$.design
        } else {
            design <- .getDefaultDesign(..., type = "analysis")
        }
    } else {
        .warnInCaseOfTwoSidedPowerArgument(...)
    }

    options <- list(...)
    if (!is.null(planThetaH0)) {
        options$thetaH0 <- planThetaH0
    }
    if (!is.null(analysisFunction) && .isTrialDesignPlan(design)) {
        context <- .getAnalysisPlanContext(design, dataInput, scenario, options, analysisFunction)
        design <- context$design
        options <- context$options
    } else if (!is.null(scenario)) {
        stopIllegalArgument("'scenario' requires a trial design plan as 'design'.",
            functionName = analysisFunction, parameter = "scenario", value = scenario,
            constraint = "scenario selection applies to a plan", diagnosticId = "analysis.scenario_without_plan")
    }
    .assertIsTrialDesign(design)
    .assertIsDataset(dataInput)
    if (dataInput$isDatasetGeneral()) {
        .assertGeneralInputMatchesDesign(design, dataInput, functionName)
    }
    design <- .resetPipeOperatorQueue(design)

    return(list(
        design = design,
        dataInput = dataInput$clone(deep = TRUE),
        options = options
    ))
}

#'
#' @title
#' Get Analysis Results
#'
#' @description
#' Calculates and returns the analysis results for the specified design and data.
#'
#' @param design A trial design or a compatible single-hypothesis means, rates or survival
#'   power or sample size plan. A plan supplies its null hypothesis, test settings
#'   and the interim Z boundaries calculated for the selected scenario.
#' @param scenario One-based plan scenario index. Required when interim Z boundaries or test directions differ between scenarios.
#' @inheritParams param_dataInput
#' @param ... Further arguments to be passed to methods (cf., separate functions in "See Also" below), e.g.,
#' \describe{
#'   	\item{\code{thetaH1} and \code{stDevH1} (or \code{assumedStDev} / \code{assumedStDevs}),
#' 		 \code{pi1}, \code{pi2}, or \code{piTreatments}, \code{piControl(s)}}{
#'       The assumed effect size, standard deviation or rates to calculate the conditional power if \code{nPlanned}
#' 		 is specified. For survival designs, \code{thetaH1} refers to the hazard ratio.
#' 		 For one-armed trials with binary outcome, only \code{pi1} can be specified, for two-armed trials with binary outcome,
#' 		 \code{pi1} and \code{pi2} can be specified referring to the assumed treatment and control rate, respectively.
#' 		 In multi-armed or enrichment designs, you can
#'   	 specify a value or a vector with elements referring to the treatment arms or the sub-populations,
#'   	 respectively. For testing rates, the parameters to be specified are \code{piTreatments} and \code{piControl}
#' 		 (multi-arm designs) and \code{piTreatments} and \code{piControls} (enrichment designs).\cr
#'   	 If not specified, the conditional power is calculated under the assumption of observed effect sizes,
#'   	 standard deviations, rates, or hazard ratios.}
#'   \item{\code{iterations}}{Iterations for simulating the power for Fisher's combination test.
#'       If the power for more than one remaining stages is to be determined for
#'       Fisher's combination test, it is estimated via simulation with specified \cr
#'       \code{iterations}, the default is \code{1000}.}
#'   \item{\code{seed}}{Seed for simulating the conditional power for Fisher's combination test.
#'       See above, default is a random seed.}
#'   \item{\code{normalApproximation}}{The type of computation of the p-values. Default is \code{FALSE} for
#'       testing means (i.e., the t test is used) and \code{TRUE} for testing rates and the hazard ratio.
#'       For testing rates, if \code{normalApproximation = FALSE} is specified, the binomial test
#'       (one sample) or the exact test of Fisher (two samples) is used for calculating the p-values.
#'       In the survival setting, \code{normalApproximation = FALSE} has no effect.
#'       For general estimates, omitting \code{normalApproximation} selects the reference
#'       distribution from the supplied degrees of freedom. \code{TRUE} uses a normal
#'       reference, and \code{FALSE} requires finite \code{df} or \code{cumDf} at each
#'       analyzed look. For inverse normal final inference, supplied stage degrees
#'       of freedom still determine the stage sizes when using a normal reference.}
#'   \item{\code{equalVariances}}{The type of t test. For testing means in two treatment groups, either
#'       the t test assuming that the variances are equal or the t test without assuming this,
#'       i.e., the test of Welch-Satterthwaite is calculated, default is \code{TRUE}.}
#'   \item{\code{stdErrorEstimate}}{Estimate of standard error for calculation of final confidence intervals for
#'       comparing rates in two treatment groups, default is \code{"pooled"}.}
#'   \item{\code{intersectionTest}}{Defines the multiple test for the intersection
#'       hypotheses in the closed system of hypotheses when testing multiple hypotheses.
#'       Five options are available in multi-arm designs: \code{"Dunnett"}, \code{"Bonferroni"}, \code{"Simes"},
#'       \code{"Sidak"}, and \code{"Hierarchical"}, default is \code{"Dunnett"}.
#'       Four options are available in population enrichment designs: \code{"SpiessensDebois"} (one subset only),
#'       \code{"Bonferroni"}, \code{"Simes"}, and \code{"Sidak"}, default is \code{"Simes"}.}
#'   \item{\code{varianceOption}}{Defines the way to calculate the variance in multiple treatment arms (> 2)
#'   	 or population enrichment designs for testing means. For multiple arms, three options are available:
#'       \code{"overallPooled"}, \code{"pairwisePooled"}, and \code{"notPooled"}, default is \code{"overallPooled"}.
#'       For enrichment designs, the options are: \code{"pooled"}, \code{"pooledFromFull"} (one subset only),
#'       and \code{"notPooled"}, default is \code{"pooled"}.}
#'   \item{\code{stratifiedAnalysis}}{For enrichment designs, typically a stratified analysis should be chosen.
#'       For testing means and rates, also a non-stratified analysis based on overall data can be performed.
#'       For survival data, only a stratified analysis is possible (see Brannath et al., 2009), default is \code{TRUE}.}
#' }
#' @inheritParams param_directionUpper
#' @inheritParams param_thetaH0
#' @inheritParams param_nPlanned
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_stage
#' @inheritParams param_maxInformation
#' @inheritParams param_informationEpsilon
#'
#' @details
#' Given a design and a dataset, at given stage the function calculates the test results
#' (effect sizes, stage-wise test statistics and p-values, overall p-values and test statistics,
#' conditional rejection probability (CRP), conditional power, Repeated Confidence Intervals (RCIs),
#' repeated overall p-values, and final stage p-values, median unbiased effect estimates,
#' and final confidence intervals.
#'
#' For a \code{\link{DatasetGeneral}} with multiple looks, group sequential designs require
#' cumulative estimates (\code{cumEst}, \code{cumSe}, optional \code{cumDf}). Inverse normal and Fisher
#' combination designs require stage-wise estimates (\code{est}, \code{se}, optional \code{df}).
#' Fixed designs accept either form. Supplying the wrong form for the design raises an error.
#' For stage-wise inputs, the analysis reports statistics for each observed stage and
#' the applicable combination test statistics and inference. Overall estimates,
#' degrees of freedom, and their tests require cumulative estimates as input.
#' Cumulative standard errors can be supplied separately with stage-wise inputs.
#' Automatic boundary recalculation is not supported for general estimates:
#' \code{maxInformation} and \code{informationEpsilon} are ignored with a warning.
#' The supplied design information rates and boundaries are retained.
#' For a general-estimates group sequential analysis, supply \code{plannedCumSe} through
#' \code{...} to calculate conditional power: one expected cumulative standard error per
#' remaining look. Values must be positive and finite and decrease strictly from the
#' current observed cumulative standard error. Differences of inverse squared standard
#' errors specify future information increments; the calculation retains the design's
#' information rates and weights. The assumed effect \code{thetaH1} defaults to the
#' current cumulative estimate. \code{nPlanned} alone is ignored for general estimates.
#' For an inverse normal general-estimates analysis, supply \code{plannedSe}: one
#' positive finite standard error for each independent future stage. These values
#' need not decrease. Supply either \code{plannedSe} or \code{plannedCumSe}, matching
#' the design. The optional \code{thetaH1} defaults to the inverse-variance weighted
#' mean of the observed stage estimates through the analyzed stage. This default
#' is shown under Default parameters and labelled as inverse-variance pooled;
#' an explicit \code{thetaH1} overrides it. This pooling supplies only the assumed
#' effect for conditional power; the observed tests remain stage-wise and overall
#' observed results remain inapplicable. Future stage statistics use normal shifts
#' with information \code{1 / plannedSe^2}; supplied degrees of freedom continue
#' to determine the observed stage p-values.
#' Conditional rejection probabilities require no future standard-error plan.
#'
#' For designs with more than two treatments arms (multi-arm designs) or enrichment designs
#' a closed combination test is performed.
#' That is, additionally the statistics to be used in a closed testing procedure are provided.
#'
#' The conditional power is calculated if the planned sample size for the subsequent stages (\code{nPlanned})
#' is specified. The conditional power is calculated either under the assumption of the observed effect or
#' under the assumption of an assumed effect, that has to be specified (see above).\cr
#' For testing rates in a two-armed trial, pi1 and pi2 typically refer to the rates in the treatment
#' and the control group, respectively. This is not mandatory, however, and so pi1 and pi2 can be interchanged.
#' In many-to-one multi-armed trials, piTreatments and piControl refer to the rates in the treatment arms and
#' the one control arm, and so they cannot be interchanged. piTreatments and piControls in enrichment designs
#' can principally be interchanged, but we use the plural form to indicate that the rates can be differently
#' specified for the sub-populations.
#'
#' Median unbiased effect estimates and confidence intervals are calculated if
#' a group sequential design or an inverse normal combination test design was chosen, i.e., it is not applicable
#' for Fisher's p-value combination test design.
#' For the inverse normal combination test design with more than two stages, a warning informs that the validity
#' of the confidence interval is theoretically shown only if no sample size change was performed.
#'
#' A final stage p-value for Fisher's combination test is calculated only if a two-stage design was chosen.
#' For Fisher's combination test, the conditional power for more than one remaining stages is estimated via simulation.
#'
#' Final stage p-values, median unbiased effect estimates, and final confidence intervals are not calculated
#' for multi-arm and enrichment designs.
#'
#' For multi-look inverse normal designs, final inference for stage-wise general estimates
#' inverts the multivariate normal crossing probability. The boundary shifts are computed
#' from the stage standard errors and inverse normal weights. With a t reference, the
#' stage p-values are converted to normal scores before combination.
#'
#' @section Note:
#' Repeated p-values are calculated by identifying the smallest global
#' significance level for which the observed test statistic would lead to
#' rejection under the same design rule. Therefore, they require that the
#' design can be re-created for arbitrary values of the global significance
#' level. For user-defined designs with fixed userAlphaSpending values,
#' this alpha-dependent design family is not uniquely defined.
#' Consequently, repeated p-values are not available for such designs.
#' Repeated p-values are also unavailable for sequential designs with
#' \code{typeBetaSpending = "bsUser"}, regardless of whether futility is binding.
#' These calculations return \code{NA} with a warning; other analysis results
#' remain available.
#'
#' @return Returns an \code{\link{AnalysisResults}} object.
#' The following generics (R generic functions) are available for this result object:
#' \itemize{
#'   \item \code{\link[=names.AnalysisResults]{names}} to obtain the field names,
#'   \item \code{\link[=print.ParameterSet]{print()}} to print the object,
#'   \item \code{\link[=summary.AnalysisResults]{summary()}} to display a summary of the object,
#'   \item \code{\link[=plot.AnalysisResults]{plot()}} to plot the object,
#'   \item \code{\link[=as.data.frame.AnalysisResults]{as.data.frame()}} to coerce the object to a \code{\link[base]{data.frame}},
#'   \item \code{\link[=as.matrix.FieldSet]{as.matrix()}} to coerce the object to a \code{\link[base]{matrix}}.
#' }
#' @template how_to_get_help_for_generics
#'
#' @seealso
#' \code{\link[=getObservedInformationRates]{getObservedInformationRates()}}
#'
#' @family analysis functions
#'
#' @template examples_get_analysis_results
#'
#' @export
#'
getAnalysisResults <- function(
        design,
        dataInput,
        ...,
        directionUpper = NA,
        thetaH0 = NA_real_,
        nPlanned = NA_real_,
        allocationRatioPlanned = 1,
        stage = NA_integer_,
        maxInformation = NULL,
        informationEpsilon = NULL,
        scenario = NULL) {
    on.exit(base::options("rpact.analysis.repeated.p.values.warnings.enabled" = "TRUE"))
    designAndDataInput <- .getDesignAndDataInput(design = design, dataInput = dataInput,
        scenario = scenario, analysisFunction = "getAnalysisResults", planThetaH0 = thetaH0, ...)
    # Preserve the unresolved design and all observations for analysis variants.
    analysisInputs <- c(list(
        dataInput = designAndDataInput$dataInput$clone(deep = TRUE),
        directionUpper = directionUpper,
        thetaH0 = thetaH0,
        nPlanned = nPlanned,
        allocationRatioPlanned = allocationRatioPlanned,
        stage = stage,
        maxInformation = maxInformation,
        informationEpsilon = informationEpsilon,
        scenario = scenario
    ), list(...))
    if (!missing(design) && !inherits(design, "Dataset")) {
        analysisInputs$design <- design$clone(deep = TRUE)
    }
    thetaH0 <- designAndDataInput$options$thetaH0
    analysisOptions <- designAndDataInput$options
    analysisOptions$thetaH0 <- NULL
    design <- designAndDataInput$design
    dataInput <- designAndDataInput$dataInput
    
    .assertAnalysisFutilityPlanAvailable(design, "getAnalysisResults")
    directionUpperDefault <- ifelse(dataInput$isDatasetSurvival(), 
        C_DIRECTION_UPPER_SURVIVAL_DEFAULT, C_DIRECTION_UPPER_DEFAULT)
    
    directionUpper <- .assertIsValidDirectionUpper(directionUpper, design,
        objectType = "analysis", userFunctionCallEnabled = TRUE, 
        default = directionUpperDefault
    )

    recalculationResult <- .getDesignWithRecalculatedBoundaries(
        design = design,
        dataInput = dataInput,
        directionUpper = directionUpper,
        thetaH0 = thetaH0,
        nPlanned = nPlanned,
        allocationRatioPlanned = allocationRatioPlanned,
        stage = stage,
        maxInformation = maxInformation,
        informationEpsilon = informationEpsilon,
        ...
    )
    design <- recalculationResult$design

    args <- c(list(
        design = design,
        dataInput = dataInput,
        directionUpper = directionUpper,
        thetaH0 = thetaH0,
        nPlanned = nPlanned,
        allocationRatioPlanned = allocationRatioPlanned,
        stage = stage
    ), analysisOptions)

    result <- NULL
    if (.isEnrichmentDataset(dataInput) || .isMultiArmDataset(dataInput)) {
        if (.isEnrichmentDataset(dataInput)) {
            fun <- .getAnalysisResultsEnrichment
        } else {
            fun <- .getAnalysisResultsMultiArm
        }
        result <- do.call(fun, args)
    } else {
        stage <- .getStageFromOptionalArguments(...,
            dataInput = dataInput,
            design = design,
            stage = stage,
            showWarnings = TRUE
        )
        .assertIsValidDataInput(dataInput = dataInput, design = design, stage = stage)
        on.exit(dataInput$.trim())
        .assertIsValidThetaH0DataInput(thetaH0, dataInput)
        if (is.null(maxInformation) || is.na(maxInformation)) {
            .assertAreSuitableInformationRates(design, dataInput, stage = stage)
        }
        .assertIsValidNPlanned(nPlanned, design$kMax, stage, required = FALSE)
        .assertIsValidAllocationRatioPlanned(allocationRatioPlanned,
            numberOfGroups = dataInput$getNumberOfGroups()
        )

        fun <- NULL
        if (dataInput$isDatasetGeneral()) {
            fun <- .getAnalysisResultsGeneral
        } else if (dataInput$isDatasetMeans()) {
            fun <- .getAnalysisResultsMeans
        } else if (dataInput$isDatasetRates()) {
            fun <- .getAnalysisResultsRates
        } else if (dataInput$isDatasetSurvival()) {
            fun <- .getAnalysisResultsSurvival
        } else {
            .fireDataInputNotSupportedException(dataInput)
        }
        thetaH0 <- .getDefaultThetaH0(dataInput, thetaH0)

        args$thetaH0 <- thetaH0
        result <- do.call(fun, args)

        if (is.null(result)) {
            .fireDataInputNotSupportedException(dataInput)
        }

        if (isTRUE(recalculationResult$informationRatesRecalculated)) {
            result$.setParameterType("maxInformation", C_PARAM_USER_DEFINED)
            if (!is.null(informationEpsilon) && !is.na(informationEpsilon)) {
                result$informationEpsilon <- informationEpsilon
                result$.setParameterType("informationEpsilon", C_PARAM_USER_DEFINED)
            }
        }
    }

    if (!is.null(result) && !is.null(recalculationResult$repeatedPValues)) {
        result$repeatedPValues <- recalculationResult$repeatedPValues
    }

    if (design$kMax > 1 && .isTrialDesignInverseNormalOrGroupSequential(design) &&
            design$typeOfDesign %in% c(C_TYPE_OF_DESIGN_AS_USER, C_TYPE_OF_DESIGN_NO_EARLY_EFFICACY)) {
        indices <- design$userAlphaSpending == 0
        if (.isEnrichmentDataset(dataInput) || .isMultiArmDataset(dataInput)) {
            result$repeatedConfidenceIntervalLowerBounds[, indices] <- NA_real_
            result$repeatedConfidenceIntervalUpperBounds[, indices] <- NA_real_
            result$repeatedPValues[, indices] <- NA_real_
        } else {
            result$repeatedConfidenceIntervalLowerBounds[indices] <- NA_real_
            result$repeatedConfidenceIntervalUpperBounds[indices] <- NA_real_
            result$repeatedPValues[indices] <- NA_real_
        }
    }

    attr(result, "rpact.analysis.inputs") <- analysisInputs
    return(result)
}

#'
#' @title
#' Get Stage Results
#'
#' @description
#' Returns summary statistics and p-values for a given data set and a given design.
#'
#' @param design A trial design or a compatible single-hypothesis means, rates or survival
#'   power or sample size plan. A plan supplies its null hypothesis, test settings
#'   and the interim Z boundaries calculated for the selected scenario.
#' @param scenario One-based plan scenario index. Required when interim Z boundaries or test directions differ between scenarios.
#' @inheritParams param_dataInput
#' @inheritParams param_stage
#' @inheritParams param_directionUpper
#' @param ... Further (optional) arguments to be passed:
#' \describe{
#'   \item{\code{thetaH0}}{The null hypothesis value,
#'       default is \code{0} for general estimates, the normal case, and the binary case,
#'       it is \code{1} for the survival case (testing the hazard ratio).\cr\cr
#'       For non-inferiority designs, \code{thetaH0} is the non-inferiority bound.
#'       That is, in case of (one-sided) testing of
#'       \itemize{
#'         \item \emph{general estimates}: a value on the scale of the supplied estimates can be specified.
#'         \item \emph{means}: a value \code{!= 0}
#'             (or a value \code{!= 1} for testing the mean ratio) can be specified.
#'         \item \emph{rates}: a value \code{!= 0}
#'             (or a value \code{!= 1} for testing the risk ratio \code{pi1 / pi2}) can be specified.
#'         \item \emph{survival data}: a bound for testing H0:
#'             \code{hazard ratio = thetaH0 != 1} can be specified.
#'       }
#'       For testing a rate in one sample, a value \code{thetaH0} in (0, 1) has to be specified for
#'       defining the null hypothesis H0: \code{pi = thetaH0}.}
#'   \item{\code{normalApproximation}}{The
#'       type of computation of the p-values. Default is \code{FALSE} for
#'       testing means (i.e., the t test is used) and \code{TRUE} for testing rates and the hazard ratio.
#'       For testing rates, if \code{normalApproximation = FALSE} is specified, the binomial test
#'       (one sample) or the exact test of Fisher (two samples) is used for calculating the p-values.
#'       In the survival setting, \code{normalApproximation = FALSE} has no effect.
#'       For general estimates, omitting \code{normalApproximation} selects the reference
#'       distribution from the supplied degrees of freedom. \code{TRUE} uses a normal
#'       reference, and \code{FALSE} requires finite \code{df} or \code{cumDf} at each
#'       analyzed look.}
#'   \item{\code{equalVariances}}{The type of t test. For testing means in two treatment groups, either
#'       the t test assuming that the variances are equal or the t test without assuming this,
#'       i.e., the test of Welch-Satterthwaite is calculated, default is \code{TRUE}.}
#'   \item{\code{intersectionTest}}{Defines the multiple test for the intersection
#'       hypotheses in the closed system of hypotheses when testing multiple hypotheses.
#'       Five options are available in multi-arm designs: \code{"Dunnett"}, \code{"Bonferroni"}, \code{"Simes"},
#'       \code{"Sidak"}, and \code{"Hierarchical"}, default is \code{"Dunnett"}.
#'       Four options are available in population enrichment designs: \code{"SpiessensDebois"} (one subset only),
#'       \code{"Bonferroni"}, \code{"Simes"}, and \code{"Sidak"}, default is \code{"Simes"}.}
#'   \item{\code{varianceOption}}{Defines the way to calculate the variance in multiple treatment arms (> 2)
#'   	 or population enrichment designs for testing means. For multiple arms, three options are available:
#'       \code{"overallPooled"}, \code{"pairwisePooled"}, and \code{"notPooled"}, default is \code{"overallPooled"}.
#'       For enrichment designs, the options are: \code{"pooled"}, \code{"pooledFromFull"} (one subset only),
#'       and \code{"notPooled"}, default is \code{"pooled"}.}
#'   \item{\code{stratifiedAnalysis}}{For enrichment designs, typically a stratified analysis should be chosen.
#'     For testing means and rates, also a non-stratified analysis based on overall data can be performed.
#'     For survival data, only a stratified analysis is possible (see Brannath et al., 2009), default is \code{TRUE}.}
#' }
#'
#' @details
#' Calculates and returns the stage results of the specified design and data input at the specified stage.
#' For general estimates, use the input form required by the design as described in
#' \code{\link{getAnalysisResults}}.
#' Overall statistics for general estimates require cumulative estimates as input.
#'
#' @return Returns a \code{\link{StageResults}} object.
#' \itemize{
#'   \item \code{\link[=names.StageResults]{names}} to obtain the field names,
#'   \item \code{\link[=print.FieldSet]{print()}} to print the object,
#'   \item \code{\link[=summary.ParameterSet]{summary()}} to display a summary of the object,
#'   \item \code{\link[=plot.StageResults]{plot()}} to plot the object,
#'   \item \code{\link[=as.data.frame.StageResults]{as.data.frame()}} to coerce the object to a \code{\link[base]{data.frame}},
#'   \item \code{\link[=as.matrix.FieldSet]{as.matrix()}} to coerce the object to a \code{\link[base]{matrix}}.
#' }
#' @template how_to_get_help_for_generics
#'
#' @family analysis functions
#'
#' @template examples_get_stage_results
#'
#' @export
#'
getStageResults <- function(
        design,
        dataInput,
        ...,
        stage = NA_integer_,
        directionUpper = NA,
        scenario = NULL) {
    designAndDataInput <- .getDesignAndDataInput(design = design, dataInput = dataInput,
        scenario = scenario, analysisFunction = "getStageResults", ...)
    # Retain the original options and all observations before endpoint processing.
    analysisInputs <- c(list(
        dataInput = designAndDataInput$dataInput$clone(deep = TRUE),
        directionUpper = directionUpper,
        scenario = scenario
    ), list(...))
    if (!missing(design) && !inherits(design, "Dataset")) {
        analysisInputs$design <- design$clone(deep = TRUE)
    }
    analysisOptions <- designAndDataInput$options
    design <- designAndDataInput$design
    dataInput <- designAndDataInput$dataInput

    if (.isEnrichmentDataset(dataInput)) {
        result <- .getStageResultsEnrichment(
            design = design,
            dataInput = dataInput,
            stage = stage,
            directionUpper = directionUpper,
            ...
        )
    } else if (.isMultiArmDataset(dataInput)) {
        result <- .getStageResultsMultiArm(
            design = design,
            dataInput = dataInput,
            stage = stage,
            directionUpper = directionUpper,
            ...
        )
    } else {
        stage <- .getStageFromOptionalArguments(...,
            dataInput = dataInput, design = design, stage = stage
        )
        .assertIsValidDataInput(dataInput = dataInput, design = design, stage = stage)
        on.exit(dataInput$.trim())

        stageOptions <- list(userFunctionCallEnabled = TRUE)
        fun <- if (dataInput$isDatasetGeneral()) {
            directionUpper <- .assertIsValidDirectionUpper(
                directionUpper, design,
                objectType = "analysis",
                userFunctionCallEnabled = TRUE,
                default = C_DIRECTION_UPPER_DEFAULT
            )
            stageOptions <- list()
            .getStageResultsGeneral
        } else if (dataInput$isDatasetMeans()) {
            .getStageResultsMeans
        } else if (dataInput$isDatasetRates()) {
            .getStageResultsRates
        } else if (dataInput$isDatasetSurvival()) {
            .getStageResultsSurvival
        } else {
            .fireDataInputNotSupportedException(dataInput)
        }
        result <- do.call(fun, c(
            list(design = design, dataInput = dataInput, stage = stage, directionUpper = directionUpper),
            stageOptions, analysisOptions
        ))
    }

    analysisInputs$stage <- result$stage
    attr(result, "rpact.analysis.inputs") <- analysisInputs
    return(result)
}

.getStageFromOptionalArguments <- function(..., dataInput, design, showWarnings = FALSE) {
    .assertIsTrialDesign(design)

    stage <- .getOptionalArgument("stage", ...)
    if (!is.null(stage) && !is.na(stage)) {
        .assertIsValidStage(stage, design$kMax)
        if (showWarnings) {
            .assertIsDataset(dataInput)
            if (stage > dataInput$getNumberOfStages()) {
                warnArgumentIgnored("'stage' (", stage, ") will be ignored because 'dataInput' ",
                    "has only ", dataInput$getNumberOfStages(), " stages defined",
                    parameter = "stage",
                    value = stage,
                    diagnosticId = "analysis.unavailable_stage"
                )
            }
        }

        return(as.integer(stage))
    }

    .assertIsDataset(dataInput)
    stage <- dataInput$getNumberOfStages()
    stage <- min(stage, design$kMax)
    stage <- as.integer(stage)
    .assertIsValidStage(stage, design$kMax)
    return(stage)
}

#'
#' @title
#' Get Test Actions
#'
#' @description
#' Returns test actions.
#'
#' @inheritParams param_stageResults
#' @param ... Only available for backward compatibility.
#'
#' @details
#' Returns the test actions of the specified design and
#' stage results at the specified stage.
#' A single-look group sequential design with stage-wise general estimates
#' uses the supplied look's p-value.
#'
#' @return Returns a \code{\link[base]{character}} vector of length \code{kMax}
#' Returns a \code{\link[base]{numeric}} vector of length \code{kMax}
#' containing the test actions of each stage.
#'
#' @family analysis functions
#'
#' @template examples_get_test_actions
#'
#' @export
#'
getTestActions <- function(stageResults, ...) {
    .warnInCaseOfUnknownArguments(functionName = "getTestActions", ...)

    stageResults <- .getStageResultsObject(stageResults,
        functionName = "getTestActions", ...
    )
    .assertIsStageResultsNonMultiHypotheses(stageResults)
    design <- stageResults$.design
    criticalValues <- .getCriticalValues(design)
    testActions <- rep(NA_character_, design$kMax)

    if (.isTrialDesignInverseNormalOrFixed(design)) {
        for (k in 1:stageResults$stage) {
            if (design$sided == 1) {
                if (k < design$kMax) {
                    if (stageResults$combInverseNormal[k] > criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else if (stageResults$combInverseNormal[k] < .getTestActionFutilityBound(design, k)) {
                        testActions[k] <- "accept and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (stageResults$combInverseNormal[k] > criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
            if (design$sided == 2) {
                if (k < design$kMax) {
                    if (abs(stageResults$combInverseNormal[k]) > criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (abs(stageResults$combInverseNormal[k]) > criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
        }
    } else if (.isTrialDesignGroupSequential(design)) {
        overallPValues <- stageResults$overallPValues
        # For a single-look group sequential design with stage-wise input,
        # the test action uses the stage-wise p-value.
        if (stageResults$isDatasetGeneral() && design$kMax == 1 &&
                stageResults$isNotApplicableParameter("overallPValues")) {
            overallPValues <- stageResults$pValues
        }
        for (k in 1:stageResults$stage) {
            if (design$sided == 1) {
                if (k < design$kMax) {
                    if (.getOneMinusQNorm(overallPValues[k]) > criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else if (.getOneMinusQNorm(overallPValues[k]) < .getTestActionFutilityBound(design, k)) {
                        testActions[k] <- "accept and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (.getOneMinusQNorm(overallPValues[k]) > criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
            if (design$sided == 2) {
                if (k < design$kMax) {
                    if (abs(.getOneMinusQNorm(overallPValues[k])) > criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (abs(.getOneMinusQNorm(overallPValues[k])) > criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
        }
    } else if (.isTrialDesignFisher(design)) {
        for (k in 1:stageResults$stage) {
            if (design$sided == 1) {
                if (k < design$kMax) {
                    if (stageResults$combFisher[k] < criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else if (stageResults$pValues[k] > design$alpha0Vec[k]) {
                        testActions[k] <- "accept and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (stageResults$combFisher[k] < criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
            if (design$sided == 2) {
                if (k < design$kMax) {
                    if (min(stageResults$combFisher[k], 1 - stageResults$combFisher[k]) < criticalValues[k]) {
                        testActions[k] <- "reject and stop"
                    } else {
                        testActions[k] <- "continue"
                    }
                } else {
                    if (min(stageResults$combFisher[k], 1 - stageResults$combFisher[k]) < criticalValues[k]) {
                        testActions[k] <- "reject"
                    } else {
                        testActions[k] <- "accept"
                    }
                }
            }
        }
    }
    return(testActions)
}

#'
#' @title
#' Get Repeated Confidence Intervals
#'
#' @description
#' Calculates and returns the lower and upper limit of the repeated confidence intervals of the trial.
#'
#' @inheritParams param_design
#' @inheritParams param_dataInput
#' @inheritParams param_directionUpper
#' @inheritParams param_tolerance
#' @inheritParams param_stage
#' @param ... Further arguments to be passed to methods (cf., separate functions in "See Also" below), e.g.,
#' \describe{
#'   \item{\code{normalApproximation}}{The type of computation of the p-values. Default is \code{FALSE} for
#'       testing means (i.e., the t test is used) and \code{TRUE} for testing rates and the hazard ratio.
#'       For testing rates, if \code{normalApproximation = FALSE} is specified, the binomial test
#'       (one sample) or the exact test of Fisher (two samples) is used for calculating the p-values.
#'       In the survival setting, \code{normalApproximation = FALSE} has no effect.
#'       For general estimates, omitting \code{normalApproximation} selects the reference
#'       distribution from the supplied degrees of freedom. \code{TRUE} uses a normal
#'       reference, and \code{FALSE} requires finite \code{df} or \code{cumDf} at each
#'       analyzed look.}
#'   \item{\code{equalVariances}}{The type of t test. For testing means in two treatment groups, either
#'       the t test assuming that the variances are equal or the t test without assuming this,
#'       i.e., the test of Welch-Satterthwaite is calculated, default is \code{TRUE}.}
#'   \item{\code{intersectionTest}}{Defines the multiple test for the intersection
#'       hypotheses in the closed system of hypotheses when testing multiple hypotheses.
#'       Five options are available in multi-arm designs: \code{"Dunnett"}, \code{"Bonferroni"}, \code{"Simes"},
#'       \code{"Sidak"}, and \code{"Hierarchical"}, default is \code{"Dunnett"}.
#'       Four options are available in population enrichment designs: \code{"SpiessensDebois"} (one subset only),
#'       \code{"Bonferroni"}, \code{"Simes"}, and \code{"Sidak"}, default is \code{"Simes"}.}
#'   \item{\code{varianceOption}}{Defines the way to calculate the variance in multiple treatment arms (> 2)
#'   	 or population enrichment designs for testing means. For multiple arms, three options are available:
#'       \code{"overallPooled"}, \code{"pairwisePooled"}, and \code{"notPooled"}, default is \code{"overallPooled"}.
#'       For enrichment designs, the options are: \code{"pooled"}, \code{"pooledFromFull"} (one subset only),
#'       and \code{"notPooled"}, default is \code{"pooled"}.}
#'   \item{\code{stratifiedAnalysis}}{For enrichment designs, typically a stratified analysis should be chosen.
#'     For testing means and rates, also a non-stratified analysis based on overall data can be performed.
#'     For survival data, only a stratified analysis is possible (see Brannath et al., 2009), default is \code{TRUE}.}
#' }
#'
#' @details
#' The repeated confidence interval at a given stage of the trial contains the
#' parameter values that are not rejected using the specified sequential design.
#' It can be calculated at each stage of the trial and can thus be used as a monitoring tool.
#'
#' The repeated confidence intervals are provided up to the specified stage.
#' For general estimates, the dataset must use the input form required by the design
#' as described in \code{\link{getAnalysisResults}}.
#'
#' @return Returns a \code{\link[base]{matrix}} with \code{2} rows
#' and \code{kMax} columns containing the lower RCI limits in the first row and
#' the upper RCI limits in the second row, where each column represents a stage.
#'
#' @family analysis functions
#'
#' @template examples_get_repeated_confidence_intervals
#'
#' @export
#'
getRepeatedConfidenceIntervals <- function(
        design,
        dataInput,
        ...,
        directionUpper = NA,
        tolerance = 1e-06,
        stage = NA_integer_) {
    .assertIsValidTolerance(tolerance)

    designAndDataInput <- .getDesignAndDataInput(
        design = design, dataInput = dataInput, functionName = "getRepeatedConfidenceIntervals", ...
    )
    design <- designAndDataInput$design
    dataInput <- designAndDataInput$dataInput

    directionUpperDefault <- ifelse(dataInput$isDatasetSurvival(), 
        C_DIRECTION_UPPER_SURVIVAL_DEFAULT, C_DIRECTION_UPPER_DEFAULT)
    directionUpper <- .assertIsValidDirectionUpper(directionUpper, design,
        objectType = "analysis", userFunctionCallEnabled = TRUE, 
        default = directionUpperDefault)

    if (.isEnrichmentDataset(dataInput)) {
        return(.getRepeatedConfidenceIntervalsEnrichment(
            design = design,
            dataInput = dataInput,
            stage = stage,
            directionUpper = directionUpper,
            ...
        ))
    }

    if (.isMultiArmDataset(dataInput)) {
        return(.getRepeatedConfidenceIntervalsMultiArm(
            design = design,
            dataInput = dataInput,
            stage = stage,
            directionUpper = directionUpper,
            ...
        ))
    }

    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design, stage = stage)
    .assertIsValidDataInput(dataInput = dataInput, design = design, stage = stage)
    on.exit(dataInput$.trim())

    if (dataInput$isDatasetGeneral() || dataInput$isDatasetMeans()) {
        return(.getRepeatedConfidenceIntervalsContinuous(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            tolerance = tolerance,
            stage = stage,
            ...
        ))
    }

    if (dataInput$isDatasetRates()) {
        return(.getRepeatedConfidenceIntervalsRates(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            tolerance = tolerance,
            stage = stage, ...
        ))
    }

    if (dataInput$isDatasetSurvival()) {
        return(.getRepeatedConfidenceIntervalsSurvival(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            tolerance = tolerance,
            stage = stage, ...
        ))
    }

    .fireDataInputNotSupportedException(dataInput)
}

.getStageResultsObject <- function(stageResults, ..., functionName) {
    if (missing(stageResults)) {
        stopMissingArgument("'stageResults' must be defined",
            functionName = ".getStageResultsObject",
            parameter = "stageResults",
            value = stageResults
        )
    }

    .stopInCaseOfIllegalStageDefinition(stageResults, ...)

    args <- list(...)
    if (.isTrialDesign(stageResults)) {
        if (length(args) == 0) {
            stopMissingArgument("'stageResults' must be defined",
                functionName = ".getStageResultsObject",
                parameter = "stageResults",
                value = stageResults
            )
        }

        stageResults <- args[[1]]
        .logDebug(
            "The separate specification of the design in ", functionName, "() is deprecated ",
            "because the 'stageResults' object contains the design already"
        )
    }

    if (.isDataset(stageResults)) {
        stageResults <- getStageResults(dataInput = stageResults, ...)
    }

    if (!.isStageResults(stageResults)) {
        for (arg in args) {
            if (.isStageResults(arg)) {
                return(arg)
            }
        }
        stopMissingArgument("'stageResults' must be defined",
            functionName = ".getStageResultsObject",
            parameter = "stageResults",
            value = stageResults
        )
    }

    return(stageResults)
}

#'
#' @title
#' Get Conditional Power
#'
#' @description
#' Calculates and returns the conditional power.
#'
#' @inheritParams param_stageResults
#' @inheritParams param_nPlanned
#' @inheritParams param_allocationRatioPlanned
#' @param ... Further (optional) arguments to be passed:
#' \describe{
#'   \item{\code{thetaH1} and \code{stDevH1} (or \code{assumedStDev} / \code{assumedStDevs}),
#' 		 \code{pi1}, \code{pi2}, or \code{piTreatments}, \code{piControl(s)}}{
#'       The assumed effect size, standard deviation or rates to calculate the conditional power if \code{nPlanned}
#' 		 is specified. For survival designs, \code{thetaH1} refers to the hazard ratio.
#' 		 For one-armed trials with binary outcome, only \code{pi1} can be specified, for two-armed trials with binary outcome,
#' 		 \code{pi1} and \code{pi2} can be specified referring to the assumed treatment and control rate, respectively.
#' 		 In multi-armed or enrichment designs, you can
#'   	 specify a value or a vector with elements referring to the treatment arms or the sub-populations,
#'   	 respectively. For testing rates, the parameters to be specified are \code{piTreatments} and \code{piControl} (multi-arm
#'   	 designs) and \code{piTreatments} and \code{piControls} (enrichment designs).\cr
#'   	 If not specified, the conditional power is calculated under the assumption of observed effect sizes,
#'   	 standard deviations, rates, or hazard ratios.}
#'   \item{\code{iterations}}{Iterations for simulating the power for Fisher's combination test.
#'       If the power for more than one remaining stages is to be determined for
#'       Fisher's combination test, it is estimated via simulation with specified \cr
#'       \code{iterations}, the default is \code{1000}.}
#'   \item{\code{seed}}{Seed for simulating the conditional power for Fisher's combination test.
#'       See above, default is a random seed.}
#' }
#'
#' @details
#' The conditional power is calculated if the planned sample size for the subsequent stages is specified.\cr
#' For testing rates in a two-armed trial, pi1 and pi2 typically refer to the rates in the treatment
#' and the control group, respectively. This is not mandatory, however, and so pi1 and pi2 can be interchanged.
#' In many-to-one multi-armed trials, piTreatments and piControl refer to the rates in the treatment arms and
#' the one control arm, and so they cannot be interchanged. piTreatments and piControls in enrichment designs
#' can principally be interchanged, but we use the plural form to indicate that the rates can be differently
#' specified for the sub-populations.
#'
#' For Fisher's combination test, the conditional power for more than one remaining stages is
#' estimated via simulation.
#'
#' @seealso
#' \code{\link[=plot.StageResults]{plot.StageResults()}} or \code{\link[=plot.AnalysisResults]{plot.AnalysisResults()}}
#' for plotting the conditional power.
#'
#' @return Returns a \code{\link{ConditionalPowerResults}} object.
#' The following generics (R generic functions) are available for this result object:
#' \itemize{
#'   \item \code{\link[=names.FieldSet]{names()}} to obtain the field names,
#'   \item \code{\link[=print.FieldSet]{print()}} to print the object,
#'   \item \code{\link[=summary.ParameterSet]{summary()}} to display a summary of the object,
#'   \item \code{\link[=plot.ParameterSet]{plot()}} to plot the object,
#'   \item \code{\link[=as.data.frame.ParameterSet]{as.data.frame()}} to coerce the object to a \code{\link[base]{data.frame}},
#'   \item \code{\link[=as.matrix.FieldSet]{as.matrix()}} to coerce the object to a \code{\link[base]{matrix}}.
#' }
#' @template how_to_get_help_for_generics
#'
#' @family analysis functions
#'
#' @template examples_get_conditional_power
#'
#' @export
#'
getConditionalPower <- function(
        stageResults,
        ...,
        nPlanned,
        allocationRatioPlanned = 1) {
    stageResults <- .getStageResultsObject(
        stageResults = stageResults,
        functionName = "getConditionalPower", ...
    )
    .assertIsValidAllocationRatioPlanned(allocationRatioPlanned, stageResults$.dataInput$getNumberOfGroups())

    conditionalPower <- NULL
    if (.isEnrichmentStageResults(stageResults)) {
        conditionalPower <- .getConditionalPowerEnrichment(
            stageResults = stageResults,
            nPlanned = nPlanned,
            allocationRatioPlanned = allocationRatioPlanned,
            ...
        )
    } else if (.isMultiArmStageResults(stageResults)) {
        conditionalPower <- .getConditionalPowerMultiArm(
            stageResults = stageResults,
            nPlanned = nPlanned,
            allocationRatioPlanned = allocationRatioPlanned,
            ...
        )
    } else {
        .assertIsStageResults(stageResults)
        if (stageResults$isDatasetMeans()) {
            conditionalPower <- .getConditionalPowerMeans(
                stageResults = stageResults,
                nPlanned = nPlanned,
                allocationRatioPlanned = allocationRatioPlanned,
                ...
            )
        } else if (stageResults$isDatasetRates()) {
            conditionalPower <- .getConditionalPowerRates(
                stageResults = stageResults,
                nPlanned = nPlanned,
                allocationRatioPlanned = allocationRatioPlanned,
                ...
            )
        } else if (stageResults$isDatasetSurvival()) {
            conditionalPower <- .getConditionalPowerSurvival(
                stageResults = stageResults,
                nPlanned = nPlanned,
                allocationRatioPlanned = allocationRatioPlanned,
                ...
            )
        }
    }
    if (!is.null(conditionalPower)) {
        addPlotData <- .getOptionalArgument("addPlotData", ...)
        if (!is.null(addPlotData) && isTRUE(addPlotData)) {
            conditionalPower$.plotData <- .getConditionalPowerPlot(
                stageResults = stageResults,
                nPlanned = nPlanned,
                allocationRatioPlanned = allocationRatioPlanned,
                ...
            )
        }

        conditionalPower$.setParameterType("nPlanned", C_PARAM_USER_DEFINED)
        conditionalPower$.setParameterType(
            "allocationRatioPlanned",
            ifelse(allocationRatioPlanned == C_ALLOCATION_RATIO_DEFAULT,
                C_PARAM_DEFAULT_VALUE, C_PARAM_USER_DEFINED
            )
        )

        return(conditionalPower)
    }

    .fireDataInputNotSupportedException(stageResults$getDataInput())
}

.getConditionalPowerPlot <- function(
        ...,
        stageResults,
        nPlanned,
        allocationRatioPlanned = NA_real_) {
    if (.isMultiArmStageResults(stageResults)) {
        return(.getConditionalPowerPlotMultiArm(
            stageResults = stageResults,
            nPlanned = nPlanned, allocationRatioPlanned = allocationRatioPlanned, ...
        ))
    }

    if (.isEnrichmentStageResults(stageResults)) {
        return(.getConditionalPowerPlotEnrichment(
            stageResults = stageResults,
            nPlanned = nPlanned, allocationRatioPlanned = allocationRatioPlanned, ...
        ))
    }

    .assertIsStageResults(stageResults)
    .stopInCaseOfIllegalStageDefinition2(...)

    stage <- stageResults$stage
    if (stage == stageResults$.design$kMax && length(nPlanned) > 0) {
        stage <- stageResults$.design$kMax - 1
    }

    .assertIsValidNPlanned(nPlanned, stageResults$.design$kMax, stage)
    if (is.na(allocationRatioPlanned)) {
        allocationRatioPlanned <- C_ALLOCATION_RATIO_DEFAULT
    }

    if (stageResults$isDatasetMeans()) {
        return(.getConditionalPowerPlotMeans(
            stageResults = stageResults,
            stage = stage,
            nPlanned = nPlanned,
            allocationRatioPlanned = allocationRatioPlanned,
            ...
        ))
    }

    if (stageResults$isDatasetRates()) {
        return(.getConditionalPowerPlotRates(
            stageResults = stageResults,
            stage = stage,
            nPlanned = nPlanned,
            allocationRatioPlanned = allocationRatioPlanned,
            ...
        ))
    }

    if (stageResults$isDatasetSurvival()) {
        return(.getConditionalPowerPlotSurvival(
            stageResults = stageResults,
            stage = stage,
            nPlanned = nPlanned,
            allocationRatioPlanned = allocationRatioPlanned,
            ...
        ))
    }

    .fireDataInputNotSupportedException(stageResults$getDataInput())
}

#'
#' @title
#' Get Repeated P Values
#'
#' @description
#' Calculates the repeated p-values for a given test results.
#'
#' @inheritParams param_stageResults
#' @inheritParams param_tolerance
#' @inheritParams param_three_dots
#'
#' @details
#' The repeated p-value at a given stage of the trial is defined as the smallest
#' significance level under which at given test design the test results
#' obtain rejection of the null hypothesis. It can be calculated at each
#' stage of the trial and can thus be used as a monitoring tool.
#'
#' The repeated p-values are provided up to the specified stage.
#'
#' In multi-arm trials, the repeated p-values are defined separately for each
#' treatment comparison within the closed testing procedure.
#'
#' @section Note:
#' Repeated p-values are calculated by identifying the smallest global
#' significance level for which the observed test statistic would lead to
#' rejection under the same design rule. Therefore, they require that the
#' design can be re-created for arbitrary values of the global significance
#' level. For user-defined designs with fixed userAlphaSpending values,
#' this alpha-dependent design family is not uniquely defined.
#' Consequently, repeated p-values are not available for such designs.
#' Repeated p-values are also unavailable for sequential designs with
#' \code{typeBetaSpending = "bsUser"}, regardless of whether futility is binding.
#' These calculations return \code{NA} with a warning; other analysis results
#' remain available.
#'
#' @return Returns a \code{\link[base]{numeric}} vector of length \code{kMax} or in case of multi-arm stage results
#' a \code{\link[base]{matrix}} (each column represents a stage, each row a comparison)
#' containing the repeated p values.
#'
#' @family analysis functions
#'
#' @template examples_get_repeated_p_values
#'
#' @export
#'
getRepeatedPValues <- function(stageResults, ..., tolerance = 1e-06) {
    .assertIsValidTolerance(tolerance)
    .assertIsValidTolerance(tolerance)
    stageResults <- .getStageResultsObject(stageResults,
        functionName = "getRepeatedPValues", ...
    )

    if (.isEnrichmentStageResults(stageResults)) {
        return(.getRepeatedPValuesEnrichment(stageResults = stageResults, tolerance = tolerance, ...))
    }

    if (.isMultiArmStageResults(stageResults)) {
        return(.getRepeatedPValuesMultiArm(stageResults = stageResults, tolerance = tolerance, ...))
    }

    .assertIsStageResults(stageResults)
    design <- stageResults$.design

    if (design$kMax == 1) {
        return(ifelse(design$sided == 1, stageResults$pValues[1],
            2 * min(stageResults$pValues[1], 1 - stageResults$pValues[1])
        ))
    }

    if (.repeatedPValuesUnavailableForUserBetaSpending(design, functionName = "getRepeatedPValues")) {
        return(rep(NA_real_, design$kMax))
    }

    if (.isTrialDesignInverseNormalOrGroupSequential(design) &&
            design$typeOfDesign %in% c(C_TYPE_OF_DESIGN_AS_USER, C_TYPE_OF_DESIGN_WT_OPTIMUM)) {
        showWarnings <- .getEnvironmentVariable(
            "RPACT_ANALYSIS_REPEATED_P_VALUES_WARNINGS_ENABLED",
            "rpact.analysis.repeated.p.values.warnings.enabled",
            default = TRUE,
            type = "logical"
        )
        if (showWarnings) {
            warnResultUnavailable("Repeated p-values not available for 'typeOfDesign' = '",
                design$typeOfDesign, "'",
                diagnosticId = "analysis.repeated_p_values_unsupported"
            )
        }
        return(rep(NA_real_, design$kMax))
    }

    if (.isTrialDesignInverseNormal(design)) {
        return(.getRepeatedPValuesInverseNormal(
            stageResults = stageResults, tolerance = tolerance, ...
        ))
    }

    if (.isTrialDesignGroupSequential(design)) {
        return(.getRepeatedPValuesGroupSequential(
            stageResults = stageResults, tolerance = tolerance, ...
        ))
    }

    if (.isTrialDesignFisher(design)) {
        if (design$method == C_FISHER_METHOD_USER_DEFINED_ALPHA) {
            warnResultUnavailable("Repeated p-values not available for 'method' = ",
                .vQuote(C_FISHER_METHOD_USER_DEFINED_ALPHA),
                diagnosticId = "analysis.repeated_p_values_unsupported"
            )
            return(rep(NA_real_, design$kMax))
        }

        return(.getRepeatedPValuesFisher(
            stageResults = stageResults, tolerance = tolerance, ...
        ))
    }

    .stopWithWrongDesignMessage(design, inclusiveConditionalDunnett = FALSE)
}

#
# Get final p-value based on inverse normal method
#
.getFinalPValueInverseNormalOrGroupSequential <- function(stageResults) {
    design <- stageResults$.design
    .assertIsTrialDesignInverseNormalOrGroupSequential(design)

    if (.isTrialDesignInverseNormal(design)) {
        stageInverseNormalOrGroupSequential <- .getStageInverseNormal(
            design = design,
            stageResults = stageResults, stage = stageResults$stage
        )
    } else {
        stageInverseNormalOrGroupSequential <- .getStageGroupSeq(
            design = design,
            stageResults = stageResults, stage = stageResults$stage
        )
    }
    finalStage <- min(stageInverseNormalOrGroupSequential, design$kMax)

    criticalValues <- .getCriticalValues(design)

    # Early stopping or at end of study
    if (stageInverseNormalOrGroupSequential < design$kMax || stageResults$stage == design$kMax) {
        if (stageInverseNormalOrGroupSequential == 1) {
            pFinal <- stageResults$pValues[1]
        } else {
            if (design$bindingFutility) {
                if (.isTrialDesignInverseNormal(design)) {
                    decisionMatrix <- matrix(
                        c(
                            .getFutilityBounds(design, 1:(finalStage - 1)), C_FUTILITY_BOUNDS_DEFAULT,
                            c(criticalValues[1:(finalStage - 1)], stageResults$combInverseNormal[finalStage])
                        ),
                        nrow = 2, byrow = TRUE
                    )
                } else {
                    decisionMatrix <- matrix(
                        c(
                            .getFutilityBounds(design, 1:(finalStage - 1)), C_FUTILITY_BOUNDS_DEFAULT,
                            c(criticalValues[1:(finalStage - 1)], .getOneMinusQNorm(stageResults$overallPValues[finalStage]))
                        ),
                        nrow = 2, byrow = TRUE
                    )
                }
            } else {
                if (.isTrialDesignInverseNormal(design)) {
                    decisionMatrix <- matrix(
                        c(
                            rep(C_FUTILITY_BOUNDS_DEFAULT, finalStage),
                            c(criticalValues[1:(finalStage - 1)], stageResults$combInverseNormal[finalStage])
                        ),
                        nrow = 2, byrow = TRUE
                    )
                } else {
                    decisionMatrix <- matrix(
                        c(
                            rep(C_FUTILITY_BOUNDS_DEFAULT, finalStage),
                            c(criticalValues[1:(finalStage - 1)], .getOneMinusQNorm(stageResults$overallPValues[finalStage]))
                        ),
                        nrow = 2, byrow = TRUE
                    )
                }
            }

            probs <- .getGroupSequentialProbabilities(
                decisionMatrix = decisionMatrix,
                informationRates = design$informationRates[1:finalStage]
            )
            pFinal <- sum(probs[3, ] - probs[2, ])
        }

        if (design$sided == 2) {
            if (stageInverseNormalOrGroupSequential == 1) {
                pFinalOtherDirection <- 1 - stageResults$pValues[1]
            } else {
                if (.isTrialDesignInverseNormal(design)) {
                    decisionMatrix <- matrix(
                        c(
                            rep(C_FUTILITY_BOUNDS_DEFAULT, finalStage),
                            c(criticalValues[1:(finalStage - 1)], -stageResults$combInverseNormal[finalStage])
                        ),
                        nrow = 2, byrow = TRUE
                    )
                } else {
                    decisionMatrix <- matrix(
                        c(
                            rep(C_FUTILITY_BOUNDS_DEFAULT, finalStage),
                            c(
                                criticalValues[1:(finalStage - 1)],
                                -.getOneMinusQNorm(stageResults$overallPValues[finalStage])
                            )
                        ),
                        nrow = 2, byrow = TRUE
                    )
                }
                probs <- .getGroupSequentialProbabilities(
                    decisionMatrix = decisionMatrix,
                    informationRates = design$informationRates[1:finalStage]
                )

                pFinalOtherDirection <- sum(probs[3, ] - probs[2, ])
            }

            pFinal <- 2 * min(pFinal, pFinalOtherDirection)
        }

        return(list(finalStage = finalStage, pFinal = pFinal))
    }

    return(list(finalStage = NA_integer_, pFinal = NA_real_))
}

.setWeightsToStageResults <- function(design, stageResults) {
    if (.isTrialDesignInverseNormal(design)) {
        stageResults$weightsInverseNormal <- .getWeightsInverseNormal(design)
        stageResults$.setParameterType("weightsInverseNormal", C_PARAM_GENERATED)
    } else if (.isTrialDesignFisher(design)) {
        stageResults$weightsFisher <- .getWeightsFisher(design)
        stageResults$.setParameterType("weightsFisher", C_PARAM_GENERATED)
    }
}

#
# Returns the weights for inverse normal statistic
#
.getWeightsInverseNormal <- function(design) {
    if (design$kMax == 1) {
        return(1)
    }

    weights <- rep(NA, design$kMax)
    weights[1] <- sqrt(design$informationRates[1])
    weights[2:design$kMax] <- sqrt(design$informationRates[2:design$kMax] -
        design$informationRates[1:(design$kMax - 1)])
    return(weights)
}

#
# Returns the weights for Fisher's combination test statistic
#
.getWeightsFisher <- function(design) {
    if (design$kMax == 1) {
        return(1)
    }

    weights <- rep(NA, design$kMax)
    weights[1] <- 1
    weights[2:design$kMax] <- sqrt((design$informationRates[2:design$kMax] -
        design$informationRates[1:(design$kMax - 1)]) / design$informationRates[1])
    return(weights)
}

#
# Returns the stage when using the inverse normal combination test
#
.getStageInverseNormal <- function(..., design, stageResults, stage) {
    criticalValues <- .getCriticalValues(design)
    for (k in 1:stage) {
        if (stageResults$combInverseNormal[k] >= criticalValues[k]) {
            return(k)
        }
        if (design$sided == 2) {
            if (stageResults$combInverseNormal[k] <= -criticalValues[k]) {
                return(k)
            }
        }

        if (design$bindingFutility && k < design$kMax &&
                stageResults$combInverseNormal[k] <= .getFutilityBounds(design, k)) {
            return(k)
        }
    }

    # no early stopping
    return(as.integer(stage + design$kMax))
}

#
# Returns the stage when using the group sequential test
#
.getStageGroupSeq <- function(..., design, stageResults, stage) {
    criticalValues <- .getCriticalValues(design)
    for (k in 1:stage) {
        if (.getOneMinusQNorm(stageResults$overallPValues[k]) >= criticalValues[k]) {
            return(k)
        }

        if (design$sided == 2) {
            if (.getOneMinusQNorm(stageResults$overallPValues[k]) <= -criticalValues[k]) {
                return(k)
            }
        }

        if (design$bindingFutility && k < design$kMax &&
                .getQNorm(max(1e-8, 1 - stageResults$overallPValues[k])) <= .getFutilityBounds(design, k)) {
            return(k)
        }
    }

    # no early stopping
    return(as.integer(stage + design$kMax))
}

#
# Returns the stage when using Fisher's combination test
#
.getStageFisher <- function(..., design, stageResults, stage) {
    for (k in 1:stage) {
        if (stageResults$combFisher[k] <= design$criticalValues[k]) {
            return(k)
        }
        if (design$sided == 2) {
            if (1 - stageResults$combFisher[k] <= design$criticalValues[k]) {
                return(k)
            }
        }

        if (design$bindingFutility && k < design$kMax && stageResults$pValues[k] >= design$alpha0Vec[k]) {
            return(k)
        }
    }

    # no early stopping
    return(as.integer(stage + design$kMax))
}

# @title
# q function
#
# @description
# Function for calculating the final p-value for two-stage design with Fisher's combination test
# and its use for calculating confidence intervals, see Wassmer & Brannath, p. 192 and Brannath et al. (2002), p. 241.
# Formula generalized for arbitrary weight in combination test.
#
.getQFunctionResult <- function(..., design, stageResults, theta, infRate) {
    alpha1 <- design$criticalValues[1]
    alpha0 <- design$alpha0Vec[1]
    if (!design$bindingFutility || (design$sided == 2)) {
        alpha0 <- 1
    }
    weightForFisher <- stageResults$weightsFisher[2]

    if (theta != 0) {
        alpha1Adj <- ifelse(alpha1 <= 0, 0,
            1 - stats::pnorm(.getOneMinusQNorm(alpha1) - theta / stageResults$overallStDevs[1] * infRate[1])
        )
    } else {
        alpha1Adj <- alpha1
    }

    if (is.na(alpha1Adj)) {
        stopRuntimeIssue("failed to calculate 'alpha1Adj'",
            functionName = ".getQFunctionResult",
            parameter = "alpha1Adj"
        )
    }

    if (theta != 0) {
        alpha0Adj <- ifelse(alpha0 >= 1, 1,
            1 - stats::pnorm(.getOneMinusQNorm(alpha0) - theta / stageResults$overallStDevs[1] * infRate[1])
        )
    } else {
        alpha0Adj <- alpha0
    }

    if (is.na(alpha0Adj)) {
        stopRuntimeIssue("failed to calculate 'alpha0Adj'",
            functionName = ".getQFunctionResult",
            parameter = "alpha0Adj"
        )
    }

    if (stageResults$pValues[1] <= alpha1Adj || stageResults$pValues[1] >= alpha0Adj) {
        return(stageResults$pValues[1])
    }

    if (weightForFisher == 1) {
        return(max(alpha1Adj, stageResults$pValues[1] * stageResults$pValues[2]) + stageResults$pValues[1] *
            stageResults$pValues[2] * (log(alpha0Adj) - log(max(
                alpha1Adj,
                stageResults$pValues[1] * stageResults$pValues[2]
            ))))
    }

    return(max(alpha1Adj, stageResults$pValues[1] * stageResults$pValues[2]^weightForFisher) +
        weightForFisher / (weightForFisher - 1) * stageResults$pValues[1]^(1 / weightForFisher) *
            stageResults$pValues[2] * (alpha0Adj^(1 - 1 / weightForFisher) -
                max(alpha1Adj, stageResults$pValues[1] * stageResults$pValues[2]^weightForFisher)^(1 - 1 /
                    weightForFisher)))
}

#
# Get final p-value based on Fisher combination test
#
.getFinalPValueFisher <- function(stageResults) {
    design <- stageResults$.design
    .assertIsTrialDesignFisher(design)
    stageFisher <- .getStageFisher(design = design, stageResults = stageResults, stage = stageResults$stage)
    finalStage <- min(stageFisher, design$kMax)

    # Early stopping or at end of study
    if (stageFisher < design$kMax || stageResults$stage == design$kMax) {
        if (stageFisher == 1) {
            pFinal <- stageResults$pValues[1]
        } else {
            if (design$kMax > 2) {
                .rpactMessage(
                    "Final p-value cannot be calculated for kMax = ", design$kMax, " ",
                    "because the function for Fisher's design is implemented only for kMax <= 2"
                )
                return(list(finalStage = NA_integer_, pFinal = NA_real_))
            }

            # Final p-value for kMax = 2
            pFinal <- .getQFunctionResult(
                design = design, stageResults = stageResults,
                theta = 0, infRate = 0
            )
        }

        if (design$sided == 2) {
            if (stageFisher == 1) {
                pFinalOtherDirection <- 1 - stageResults$pValues[1]
            } else {
                stageResults$pValues <- 1 - stageResults$pValues
                pFinalOtherDirection <- .getQFunctionResult(
                    design = design, stageResults = stageResults,
                    theta = 0, infRate = 0
                )
                stageResults$pValues <- 1 - stageResults$pValues
            }

            # Final p-value for kMax = 2
            pFinal <- 2 * min(pFinal, pFinalOtherDirection)
        }

        return(list(finalStage = finalStage, pFinal = pFinal))
    }

    return(list(finalStage = NA_integer_, pFinal = NA_real_))
}

#'
#' @title
#' Get Final P Value
#'
#' @description
#' Returns the final p-value for given stage results.
#'
#' @inheritParams param_stageResults
#' @param ... Only available for backward compatibility.
#'
#' @return Returns a \code{\link[base]{list}} containing
#' \itemize{
#'   \item \code{finalStage},
#'   \item \code{pFinal}.
#' }
#'
#' @details
#' The calculation of the final p-value is based on the stage-wise ordering of the sample space.
#' This enables the calculation for both the non-adaptive and the adaptive case.
#' For Fisher's combination test, it is available for \code{kMax = 2} only.
#'
#' @family analysis functions
#'
#' @template examples_get_final_p_value
#'
#' @export
#'
getFinalPValue <- function(stageResults, ...) {
    stageResults <- .getStageResultsObject(stageResults,
        functionName = "getFinalPValue", ...
    )

    .assertIsStageResultsNonMultiHypotheses(stageResults)

    if (stageResults$.design$kMax == 1) {
        warnResultUnavailable("Final p-value is not available for fixed designs",
            diagnosticId = "analysis.fixed_design_inference"
        )
        return(list(finalStage = NA_integer_, pFinal = NA_real_))
    }

    finalPValue <- NULL
    if (.isTrialDesignInverseNormalOrGroupSequential(stageResults$.design)) {
        finalPValue <- .getFinalPValueInverseNormalOrGroupSequential(stageResults)
    } else if (.isTrialDesignFisher(stageResults$.design)) {
        finalPValue <- .getFinalPValueFisher(stageResults)
    }

    if (is.null(finalPValue)) {
        .stopWithWrongDesignMessage(stageResults$.design,
            inclusiveConditionalDunnett = .isMultiArmStageResults(stageResults)
        )
    }

    if (stageResults$.design$kMax > 1 && is.na(finalPValue$finalStage) &&
            (length(finalPValue$pFinal) == 0 || all(is.na(finalPValue$pFinal)))) {
        if (.getOptionalArgument("showWarnings", optionalArgumentDefaultValue = TRUE, ...)) {
            warnResultUnavailable("Final p-value not calculated because final stage not reached",
                diagnosticId = "analysis.final_stage_data_required"
            )
        }
    }

    return(finalPValue)
}

.getVectorWithFinalValueAtFinalStage <- function(..., kMax, finalValue, finalStage) {
    v <- rep(NA_real_, kMax)
    if (is.null(finalValue) || is.na(finalValue) ||
            is.null(finalStage) || is.na(finalStage) ||
            finalStage < 1 || finalStage > kMax) {
        return(v)
    }

    v[finalStage] <- finalValue
    return(v)
}

#'
#' @title
#' Get Final Confidence Interval
#'
#' @description
#' Returns the final confidence interval for the parameter of interest.
#' It is based on the prototype case, i.e., the test for testing a mean for
#' normally distributed variables.
#'
#' @inheritParams param_design
#' @inheritParams param_dataInput
#' @param ... Further (optional) arguments to be passed:
#' \describe{
#'   \item{\code{normalApproximation}}{
#'       The type of computation of the p-values. Default is \code{FALSE} for
#'       testing means (i.e., the t test is used) and TRUE for testing rates and the hazard ratio.
#'       For testing rates, if \code{normalApproximation = FALSE} is specified, the binomial test
#'       (one sample) or the exact test of Fisher (two samples) is used for calculating the p-values.
#'       In the survival setting, \code{normalApproximation = FALSE} has no effect.
#'       For general estimates, omitting \code{normalApproximation} selects the reference
#'       distribution from the supplied degrees of freedom. \code{TRUE} uses a normal
#'       reference, and \code{FALSE} requires finite \code{df} or \code{cumDf} at each
#'       analyzed look. For inverse normal final inference, supplied stage degrees
#'       of freedom still determine the stage sizes when using a normal reference.}
#'   \item{\code{equalVariances}}{The type of t test. For testing means in two treatment groups, either
#'       the t test assuming that the variances are equal or the t test without assuming this,
#'       i.e., the test of Welch-Satterthwaite is calculated, default is \code{TRUE}.}
#'   \item{\code{stdErrorEstimate}}{Estimate of standard error for calculation of final confidence intervals for
#'       comparing rates in two treatment groups, default is \code{"pooled"}.}
#' }
#' @inheritParams param_thetaH0
#' @inheritParams param_directionUpper
#' @inheritParams param_tolerance
#' @inheritParams param_stage
#'
#' @details
#' Depending on \code{design} and \code{dataInput} the final confidence interval and median unbiased estimate
#' that is based on the stage-wise ordering of the sample space will be calculated and returned.
#' For general estimates in group sequential and inverse normal designs, final inference uses the
#' first stopping look or the final planned look, whichever comes first. At an interim look where
#' the trial continues, final inference is unavailable. Confidence limits after look one use the
#' sequential normal model on the boundary scale.
#' For multi-look inverse normal designs, final inference for stage-wise general estimates
#' inverts the multivariate normal crossing probability. The boundary shifts are computed
#' from the stage standard errors and inverse normal weights. With a t reference, the
#' stage p-values are converted to normal scores before combination.
#' For Fisher combination tests with general estimates, final inference is available only at look one.
#'
#' For the inverse normal combination test design with more than two
#' stages, a warning informs that the validity of the confidence interval is theoretically shown only if
#' no sample size change was performed.
#'
#' @return Returns a \code{\link[base]{list}} containing
#' \itemize{
#'   \item \code{finalStage},
#'   \item \code{medianUnbiased},
#'   \item \code{finalConfidenceInterval},
#'   \item \code{medianUnbiasedGeneral} and \code{finalConfidenceIntervalGeneral} for endpoints
#'     that also return inference on the standardized scale.
#' }
#'
#' @family analysis functions
#'
#' @template examples_get_final_confidence_interval
#'
#' @export
#'
getFinalConfidenceInterval <- function(
        design,
        dataInput,
        ...,
        directionUpper = NA,
        thetaH0 = NA_real_,
        tolerance = 1e-06,
        stage = NA_integer_) {
    .assertIsValidTolerance(tolerance)

    designAndDataInput <- .getDesignAndDataInput(
        design = design, dataInput = dataInput, functionName = "getFinalConfidenceInterval", ...
    )
    design <- designAndDataInput$design
    dataInput <- designAndDataInput$dataInput

    if (!dataInput$isDatasetMeans()) {
        .warnInCaseOfUnknownArguments(
            functionName = "getFinalConfidenceInterval",
            ignore = c(
                .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(design),
                if (design$kMax == 1) {
                    "power"
                },
                "normalApproximation",
                if (dataInput$isDatasetRates()) {
                    "stdErrorEstimate"
                }
            ),
            ...
        )
    }

    stage <- .getStageFromOptionalArguments(..., dataInput = dataInput, design = design, stage = stage)
    .assertIsValidDataInput(dataInput = dataInput, design = design, stage = stage)

    .assertIsDatasetNonMultiHypotheses(dataInput)
    on.exit(dataInput$.trim())

    if (design$kMax == 1) {
        warnResultUnavailable("Final confidence interval is not available for fixed sample designs",
            diagnosticId = "analysis.fixed_design_inference"
        )
    }

    if (design$kMax > 1 && design$bindingFutility && !.isTrialDesignFisher(design)) {
        warnNotValidated("Two-sided final confidence bounds are not appropriate for binding futility case, ",
            "use one-sided version (i.e., one bound) only",
            diagnosticId = "analysis.binding_futility_confidence_bound"
        )
    }

    directionUpperDefault <- ifelse(dataInput$isDatasetSurvival(), 
        C_DIRECTION_UPPER_SURVIVAL_DEFAULT, C_DIRECTION_UPPER_DEFAULT)
    directionUpper <- .assertIsValidDirectionUpper(directionUpper, design,
        objectType = "analysis", userFunctionCallEnabled = TRUE, 
        default = directionUpperDefault)

    finalConfidenceInterval <- NULL
    if (dataInput$isDatasetGeneral()) {
        normalApproximation <- .getOptionalArgument(
            "normalApproximation", ..., optionalArgumentDefaultValue = C_NORMAL_APPROXIMATION_GENERAL_DEFAULT
        )
        .assertGeneralNormalApproximation(dataInput, stage, normalApproximation, "getFinalConfidenceInterval")
        stageResults <- .getStageResultsGeneral(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            thetaH0 = thetaH0,
            stage = stage,
            normalApproximation = normalApproximation
        )
        finalConfidenceInterval <- .getFinalConfidenceIntervalGeneral(
            stageResults, tolerance, normalApproximation = normalApproximation
        )
    } else if (dataInput$isDatasetMeans()) {
        finalConfidenceInterval <- .getFinalConfidenceIntervalMeans(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            thetaH0 = thetaH0,
            tolerance = tolerance,
            stage = stage,
            ...
        )
    } else if (dataInput$isDatasetRates()) {
        stdErrorEstimate <- .getOptionalArgument("stdErrorEstimate",
            optionalArgumentDefaultValue = NA_character_, ...
        )
        if (!.isTrialDesignFisher(design)) {
            stdErrorEstimate <- .assertIsValidStdErrorEstimateRates(stdErrorEstimate, dataInput)
        }

        normalApproximation <- .getOptionalArgument("normalApproximation",
            optionalArgumentDefaultValue = C_NORMAL_APPROXIMATION_RATES_DEFAULT, ...
        )

        finalConfidenceInterval <- .getFinalConfidenceIntervalRates(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            thetaH0 = thetaH0,
            tolerance = tolerance,
            stage = stage,
            stdErrorEstimate = stdErrorEstimate,
            normalApproximation = normalApproximation
        )
    } else if (dataInput$isDatasetSurvival()) {
        finalConfidenceInterval <- .getFinalConfidenceIntervalSurvival(
            design = design,
            dataInput = dataInput,
            directionUpper = directionUpper,
            thetaH0 = thetaH0,
            tolerance = tolerance,
            stage = stage
        )
    }

    if (is.null(finalConfidenceInterval)) {
        .fireDataInputNotSupportedException(dataInput)
    }

    if (design$kMax > 1 && is.na(finalConfidenceInterval$finalStage) &&
            (length(finalConfidenceInterval$finalConfidenceInterval) == 0 ||
                all(is.na(finalConfidenceInterval$finalConfidenceInterval)))) {
        warnResultUnavailable("Final confidence interval not calculated because final stage not reached",
            diagnosticId = "analysis.final_stage_data_required"
        )
    }

    return(finalConfidenceInterval)
}

#
# Check the unsupported user-defined beta-spending case before inversion.
#
.repeatedPValuesUnavailableForUserBetaSpending <- function(design, functionName) {
    if (!.isTrialDesignInverseNormalOrGroupSequential(design) || design$kMax == 1 ||
            design$typeBetaSpending != C_TYPE_OF_DESIGN_BS_USER) {
        return(FALSE)
    }
    if (.getEnvironmentVariable(
        "RPACT_ANALYSIS_REPEATED_P_VALUES_WARNINGS_ENABLED",
        "rpact.analysis.repeated.p.values.warnings.enabled",
        default = TRUE,
        type = "logical"
    )) {
        warnResultUnavailable(
            "Repeated p-values not available for 'typeBetaSpending' = 'bsUser'",
            functionName = functionName,
            parameter = "typeBetaSpending", value = design$typeBetaSpending,
            constraint = "repeated p-values require a supported beta-spending rule",
            diagnosticId = "analysis.repeated_p_values_unsupported",
            context = list(bindingFutility = design$bindingFutility)
        )
    }
    return(TRUE)
}

#
# Get repeated p-values based on group sequential test
#
.getRepeatedPValuesGroupSequential <- function(
        ...,
        stageResults,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    .warnInCaseOfUnknownArguments(functionName = ".getRepeatedPValuesGroupSequential", ...)

    design <- stageResults$.design

    .assertIsTrialDesignInverseNormalOrGroupSequential(design)

    repeatedPValues <- rep(NA_real_, design$kMax)
    futilityBounds <- .getFutilityBounds(design)
    if (design$typeOfDesign == C_TYPE_OF_DESIGN_HP && stageResults$stage == design$kMax) {
        if (!is.na(stageResults$overallPValues[design$kMax]) &&
                .getOneMinusQNorm(stageResults$overallPValues[design$kMax]) == Inf) {
            repeatedPValues[design$kMax] <- tolerance
        } else {
            startTime <- Sys.time()
            lower <- .getDesignGroupSequential(
                kMax = design$kMax,
                sided = design$sided,
                informationRates = design$informationRates,
                typeOfDesign = C_TYPE_OF_DESIGN_HP,
                futilityBounds = futilityBounds,
                bindingFutility = design$bindingFutility
            )$alphaSpent[design$kMax - 1] + tolerance
            upper <- 0.5
            repeatedPValues[design$kMax] <- .getOneDimensionalRootBisectionMethod(
                fun = function(level) {
                    y <- .getDesignGroupSequential(
                        kMax = design$kMax, alpha = level,
                        sided = design$sided,
                        informationRates = design$informationRates,
                        typeOfDesign = C_TYPE_OF_DESIGN_HP,
                        futilityBounds = futilityBounds,
                        bindingFutility = design$bindingFutility
                    )
                    if (design$sided == 2) {
                        return(y$criticalValues[design$kMax] -
                            abs(.getOneMinusQNorm(stageResults$overallPValues[design$kMax])))
                    }

                    return(y$criticalValues[design$kMax] -
                        .getOneMinusQNorm(stageResults$overallPValues[design$kMax]))
                }, lower = lower, 
                upper = upper,
                tolerance = tolerance, 
                direction = -1,
                acceptResultsOutOfTolerance = TRUE, 
                suppressWarnings = TRUE,
                callingFunctionInformation = ".getRepeatedPValuesGroupSequential"
            )
            .logProgress("Repeated p-values for final stage calculated", startTime = startTime)
        }
    } else {
        typeOfDesign <- design$typeOfDesign
        deltaWT <- design$deltaWT
        typeBetaSpending <- design$typeBetaSpending

        if (!design$bindingFutility) {
            if (design$typeOfDesign == C_TYPE_OF_DESIGN_PT) {
                typeOfDesign <- C_TYPE_OF_DESIGN_WT
                deltaWT <- design$deltaPT1
            }
            if (design$typeBetaSpending != "none") {
                typeBetaSpending <- "none"
            }
        } else if ((design$typeOfDesign == C_TYPE_OF_DESIGN_PT) || (design$typeBetaSpending != "none")) {
            .rpactMessage("Calculation of repeated p-values might take a while for binding case, please wait...")
        }

        for (k in 1:stageResults$stage) {
            if (!is.na(stageResults$overallPValues[k]) && .getOneMinusQNorm(stageResults$overallPValues[k]) == Inf) {
                repeatedPValues[k] <- tolerance
            } else {
                startTime <- Sys.time()
                upper <- 0.5
                repeatedPValues[k] <- .getOneDimensionalRootBisectionMethod(
                    fun = function(level) {
                        y <- .getDesignGroupSequential(
                            kMax = design$kMax, alpha = level,
                            sided = design$sided,
                            informationRates = design$informationRates,
                            typeOfDesign = typeOfDesign,
                            typeBetaSpending = typeBetaSpending,
                            gammaB = design$gammaB,
                            deltaWT = deltaWT,
                            deltaPT0 = design$deltaPT0,
                            deltaPT1 = design$deltaPT1,
                            beta = design$beta,
                            gammaA = design$gammaA,
                            futilityBounds = futilityBounds,
                            bindingFutility = design$bindingFutility
                        )
                        if (design$sided == 2) {
                            return(y$criticalValues[k] - abs(.getOneMinusQNorm(stageResults$overallPValues[k])))
                        }

                        return(y$criticalValues[k] - .getOneMinusQNorm(stageResults$overallPValues[k]))
                    }, lower = tolerance, 
                    upper = upper,
                    tolerance = tolerance, 
                    direction = -1,
                    acceptResultsOutOfTolerance = TRUE, 
                    suppressWarnings = TRUE,
                    callingFunctionInformation = ".getRepeatedPValuesGroupSequential"
                )
                .logProgress("Repeated p-values of stage %s calculated", startTime = startTime, k)
            }
        }
    }

    return(repeatedPValues)
}

#
# Get repeated p-values based on inverse normal method
#
.getRepeatedPValuesInverseNormal <- function(
        ...,
        stageResults,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    design <- stageResults$.design
    .assertIsTrialDesignInverseNormalOrGroupSequential(design)
    .warnInCaseOfUnknownArguments(functionName = ".getRepeatedPValuesInverseNormal", ...)

    repeatedPValues <- rep(NA_real_, design$kMax)
    futilityBounds <- .getFutilityBounds(design)
    if (design$typeOfDesign == C_TYPE_OF_DESIGN_HP && stageResults$stage == design$kMax) {
        if (!is.na(stageResults$combInverseNormal[design$kMax]) &&
                stageResults$combInverseNormal[design$kMax] == Inf) {
            repeatedPValues[design$kMax] <- tolerance
        } else {
            startTime <- Sys.time()
            lower <- .getDesignGroupSequential(
                kMax = design$kMax,
                sided = design$sided,
                informationRates = design$informationRates,
                typeOfDesign = C_TYPE_OF_DESIGN_HP,
                futilityBounds = futilityBounds,
                bindingFutility = design$bindingFutility
            )$alphaSpent[design$kMax - 1] + tolerance
            upper <- 0.5
            repeatedPValues[design$kMax] <- .getOneDimensionalRootBisectionMethod(
                fun = function(level) {
                    y <- .getDesignGroupSequential(
                        kMax = design$kMax,
                        alpha = level,
                        sided = design$sided,
                        informationRates = design$informationRates,
                        typeOfDesign = C_TYPE_OF_DESIGN_HP,
                        futilityBounds = futilityBounds,
                        bindingFutility = design$bindingFutility
                    )
                    if (design$sided == 2) {
                        return(y$criticalValues[design$kMax] -
                            abs(stageResults$combInverseNormal[design$kMax]))
                    }

                    return(y$criticalValues[design$kMax] - stageResults$combInverseNormal[design$kMax])
                }, lower = lower, 
                upper = upper,
                tolerance = tolerance, 
                direction = -1,
                acceptResultsOutOfTolerance = TRUE, 
                suppressWarnings = TRUE,
                callingFunctionInformation = ".getRepeatedPValuesInverseNormal"
            )
            .logProgress("Repeated p-values for final stage calculated", startTime = startTime)
        }
    } else {
        typeOfDesign <- design$typeOfDesign
        deltaWT <- design$deltaWT
        typeBetaSpending <- design$typeBetaSpending

        if (!design$bindingFutility) {
            if (design$typeOfDesign == C_TYPE_OF_DESIGN_PT) {
                typeOfDesign <- C_TYPE_OF_DESIGN_WT
                deltaWT <- design$deltaPT1
            }
            if (design$typeBetaSpending != "none") {
                typeBetaSpending <- "none"
            }
        } else if ((design$typeOfDesign == C_TYPE_OF_DESIGN_PT) || (design$typeBetaSpending != "none")) {
            .rpactMessage("Calculation of repeated p-values might take a while for binding case, please wait...")
        }

        for (k in 1:stageResults$stage) {
            if (!is.na(stageResults$combInverseNormal[k]) && (stageResults$combInverseNormal[k] == Inf)) {
                repeatedPValues[k] <- tolerance
            } else {
                startTime <- Sys.time()
                upper <- 0.5
                repeatedPValues[k] <- .getOneDimensionalRootBisectionMethod(
                    fun = function(level) {
                        y <- .getDesignGroupSequential(
                            kMax = design$kMax,
                            alpha = level,
                            sided = design$sided,
                            informationRates = design$informationRates,
                            typeOfDesign = typeOfDesign,
                            typeBetaSpending = typeBetaSpending,
                            gammaB = design$gammaB,
                            deltaWT = deltaWT,
                            deltaPT0 = design$deltaPT0,
                            deltaPT1 = design$deltaPT1,
                            beta = design$beta,
                            gammaA = design$gammaA,
                            futilityBounds = futilityBounds,
                            bindingFutility = design$bindingFutility
                        )
                        if (design$sided == 2) {
                            return(y$criticalValues[k] - abs(stageResults$combInverseNormal[k]))
                        }

                        return(y$criticalValues[k] - stageResults$combInverseNormal[k])
                    }, lower = tolerance, 
                    upper = upper,
                    tolerance = tolerance, 
                    direction = -1,
                    acceptResultsOutOfTolerance = TRUE, 
                    suppressWarnings = TRUE,
                    callingFunctionInformation = ".getRepeatedPValuesInverseNormal"
                )
                .logProgress("Repeated p-values of stage %s calculated", startTime = startTime, k)
            }
        }
    }

    return(repeatedPValues)
}

#
# Get repeated p-values based on Fisher combination test
#
.getRepeatedPValuesFisher <- function(
        ...,
        stageResults,
        tolerance = C_ANALYSIS_TOLERANCE_DEFAULT) {
    .warnInCaseOfUnknownArguments(functionName = ".getRepeatedPValuesFisher", ...)

    design <- stageResults$.design
    .assertIsTrialDesignFisher(design)

    repeatedPValues <- rep(NA_real_, design$kMax)
    for (k in 1:stageResults$stage) {
        if (!is.na(stageResults$combFisher[k]) && (stageResults$combFisher[k] == 0)) {
            repeatedPValues[k] <- tolerance
        } else {
            startTime <- Sys.time()
            repeatedPValues[k] <- .getOneDimensionalRootBisectionMethod(
                fun = function(level) {
                    y <- .getDesignFisher(
                        kMax = design$kMax,
                        alpha = level,
                        sided = design$sided,
                        informationRates = design$informationRates,
                        alpha0Vec = design$alpha0Vec,
                        bindingFutility = design$bindingFutility,
                        method = design$method
                    )
                    if (design$sided == 2) {
                        combFisherNegStagek <- prod((1 -
                            stageResults$pValues[1:k])^stageResults$weightsFisher[1:k])
                        return(y$criticalValues[k] - min(stageResults$combFisher[k], combFisherNegStagek))
                    }
                    return(y$criticalValues[k] - stageResults$combFisher[k])
                },
                lower = tolerance, 
                upper = 0.5, 
                tolerance = tolerance, 
                direction = 1,
                acceptResultsOutOfTolerance = TRUE, 
                suppressWarnings = TRUE,
                callingFunctionInformation = ".getRepeatedPValuesFisher"
            )
            .logProgress("Repeated p-values of stage %s calculated", startTime = startTime, k)
        }
    }

    return(repeatedPValues)
}

.getRejectValueConditionalPowerFisher <- function(
        ...,
        kMax,
        alpha0Vec,
        criticalValues,
        weightsFisher,
        pValues,
        currentKMax,
        thetaH1,
        stage,
        nPlanned) {
    pValues <- c(pValues[1:stage], 1 - stats::pnorm(stats::rnorm(
        kMax - stage,
        thetaH1 * sqrt(nPlanned[(stage + 1):currentKMax])
    )))
    for (j in 1:currentKMax) {
        reject <- .getRejectValueFisherForOneStage(
            kMax = currentKMax,
            alpha0Vec = alpha0Vec, criticalValues = criticalValues,
            weightsFisher = weightsFisher, stage = j, pValues = pValues
        )
        if (reject >= 0) {
            return(reject)
        }
    }
    return(0)
}

.getRejectValueFisherForOneStage <- function(
        ...,
        kMax,
        alpha0Vec,
        criticalValues,
        weightsFisher,
        stage,
        pValues) {
    if (stage < kMax && pValues[stage] >= alpha0Vec[stage]) {
        return(0)
    }

    p <- prod(pValues[1:stage]^weightsFisher[1:stage])
    if (is.na(p)) {
        stopRuntimeIssue("calculation of 'p' failed for stage ",
            stage, " ('pValues' = ", .arrayToString(pValues),
            ", 'weightsFisher' = ", .arrayToString(weightsFisher), ")",
            functionName = ".getRejectValueFisherForOneStage",
            parameter = "p",
            relatedParameter = "pValues",
            relatedValue = pValues
        )
    }
    if (is.na(criticalValues[stage])) {
        stopRuntimeIssue("no critical value available for stage ",
            stage, " ('criticalValues' = ", .arrayToString(criticalValues), ")",
            functionName = ".getRejectValueFisherForOneStage",
            parameter = "criticalValues",
            value = criticalValues
        )
    }

    if (p < criticalValues[stage]) {
        return(1)
    }

    return(-1)
}

.getRejectValueCrpFisher <- function(
        ...,
        kMax,
        alpha0Vec,
        criticalValues,
        weightsFisher,
        k,
        stageResults) {
    pValues <- c(stageResults$pValues[1:k], stats::runif(kMax - k))
    for (stage in 1:kMax) {
        reject <- .getRejectValueFisherForOneStage(
            kMax = kMax, alpha0Vec = alpha0Vec,
            criticalValues = criticalValues, weightsFisher = weightsFisher, stage = stage,
            pValues = pValues
        )
        if (reject >= 0) {
            return(reject)
        }
    }
    return(0)
}

#
# Get CRP based on inverse normal or group sequential method
#
.getConditionalRejectionProbabilitiesInverseNormalorGroupSequential <- function(..., stageResults) {
    .warnInCaseOfUnknownArguments(
        functionName =
            ".getConditionalRejectionProbabilitiesInverseNormalorGroupSequential",
        ignore = c("design"), ...
    )

    design <- stageResults$.design
    .assertIsTrialDesignInverseNormalOrGroupSequential(design)

    criticalValues <- .getCriticalValues(design)
    informationRates <- design$informationRates
    weights <- stageResults$weightsInverseNormal
    if (design$bindingFutility) {
        futilityBounds <- .getFutilityBounds(design, phase = "analysis")
    }

    kMax <- design$kMax
    conditionalRejectionProbabilities <- rep(NA_real_, kMax)
    if (kMax == 1) {
        return(NA_real_)
    }

    for (k in 1:min(kMax - 1, stageResults$stage)) {
        if (.isTrialDesignInverseNormal(design)) {
            # Shifted decision region for use in getGroupSeqProbs
            upperShiftedDecision <- criticalValues[(k + 1):kMax] * sqrt(sum(weights[1:k]^2) +
                cumsum(weights[(k + 1):kMax]^2)) / sqrt(cumsum(weights[(k + 1):kMax]^2)) -
                as.vector(weights[1:k] %*% .getOneMinusQNorm(stageResults$pValues[1:k])) /
                    sqrt(cumsum(weights[(k + 1):kMax]^2))
            if (design$sided == 2) {
                lowerShiftedDecision <- -criticalValues[(k + 1):kMax] * sqrt(sum(weights[1:k]^2) +
                    cumsum(weights[(k + 1):kMax]^2)) / sqrt(cumsum(weights[(k + 1):kMax]^2)) -
                    as.vector(weights[1:k] %*% .getOneMinusQNorm(stageResults$pValues[1:k])) /
                        sqrt(cumsum(weights[(k + 1):kMax]^2))
            }
            if (!design$bindingFutility || k == kMax - 1) {
                shiftedFutilityBounds <- c()
            } else {
                shiftedFutilityBounds <- futilityBounds[(k + 1):(kMax - 1)] *
                    sqrt(sum(weights[1:k]^2) + cumsum(weights[(k + 1):(kMax - 1)]^2)) /
                    sqrt(cumsum(weights[(k + 1):(kMax - 1)]^2)) -
                    as.vector(weights[1:k] %*% .getOneMinusQNorm(stageResults$pValues[1:k])) /
                        sqrt(cumsum(weights[(k + 1):(kMax - 1)]^2))
            }
        } else {
            # Shifted decision region for use in getGroupSeqProbs
            upperShiftedDecision <- criticalValues[(k + 1):kMax] *
                sqrt(sum(weights[1:k]^2) + cumsum(weights[(k + 1):kMax]^2)) /
                sqrt(cumsum(weights[(k + 1):kMax]^2)) -
                .getOneMinusQNorm(stageResults$overallPValues[k]) * sqrt(sum(weights[1:k]^2)) /
                    sqrt(cumsum(weights[(k + 1):kMax]^2))
            if (design$sided == 2) {
                lowerShiftedDecision <- -criticalValues[(k + 1):kMax] *
                    sqrt(sum(weights[1:k]^2) + cumsum(weights[(k + 1):kMax]^2)) /
                    sqrt(cumsum(weights[(k + 1):kMax]^2)) -
                    .getOneMinusQNorm(stageResults$overallPValues[k]) * sqrt(sum(weights[1:k]^2)) /
                        sqrt(cumsum(weights[(k + 1):kMax]^2))
            }
            if (!design$bindingFutility || k == kMax - 1) {
                shiftedFutilityBounds <- c()
            } else {
                shiftedFutilityBounds <- futilityBounds[(k + 1):(kMax - 1)] *
                    sqrt(sum(weights[1:k]^2) + cumsum(weights[(k + 1):(kMax - 1)]^2)) /
                    sqrt(cumsum(weights[(k + 1):(kMax - 1)]^2)) -
                    .getOneMinusQNorm(stageResults$overallPValues[k]) * sqrt(sum(weights[1:k]^2)) /
                        sqrt(cumsum(weights[(k + 1):(kMax - 1)]^2))
            }
        }

        # Scaled information for use in getGroupSeqProbs
        scaledInformation <- (informationRates[(k + 1):kMax] - informationRates[k]) /
            (1 - informationRates[k])

        if (design$sided == 2) {
            decisionMatrix <- matrix(c(lowerShiftedDecision, upperShiftedDecision), nrow = 2, byrow = TRUE)
            probs <- .getGroupSequentialProbabilities(decisionMatrix = decisionMatrix, informationRates = scaledInformation)
            crp <- sum(probs[3, ] - probs[2, ] + probs[1, ])
        } else {
            if (design$bindingFutility) {
                decisionMatrix <- matrix(c(shiftedFutilityBounds, C_FUTILITY_BOUNDS_DEFAULT, upperShiftedDecision),
                    nrow = 2, byrow = TRUE
                )
            } else {
                decisionMatrix <- matrix(c(rep(C_FUTILITY_BOUNDS_DEFAULT, kMax - k), upperShiftedDecision),
                    nrow = 2, byrow = TRUE
                )
            }
            probs <- .getGroupSequentialProbabilities(
                decisionMatrix = decisionMatrix,
                informationRates = scaledInformation
            )
            crp <- sum(probs[3, ] - probs[2, ])
        }
        conditionalRejectionProbabilities[k] <- crp
    }

    if (design$bindingFutility) {
        for (k in 1:min(kMax - 1, stageResults$stage)) {
            if (!is.na(futilityBounds[k])) {
                if (.isTrialDesignInverseNormal(design)) {
                    if (stageResults$combInverseNormal[k] <= futilityBounds[k]) {
                        conditionalRejectionProbabilities[k:stageResults$stage] <- 0
                    }
                } else {
                    if (.getOneMinusQNorm(stageResults$overallPValues[k]) <= futilityBounds[k]) {
                        conditionalRejectionProbabilities[k:stageResults$stage] <- 0
                    }
                }
            }
        }
    }

    return(conditionalRejectionProbabilities)
}

#
# Get CRP based on Fisher combination test
#
.getConditionalRejectionProbabilitiesFisher <- function(..., stageResults) {
    .warnInCaseOfUnknownArguments(
        functionName =
            ".getConditionalRejectionProbabilitiesFisher", ignore = c("stage", "design"), ...
    )

    design <- stageResults$.design
    .assertIsTrialDesignFisher(design)

    kMax <- design$kMax
    if (kMax == 1) {
        return(NA_real_)
    }

    criticalValues <- .getCriticalValues(design)
    weights <- stageResults$weightsFisher
    if (design$bindingFutility) {
        alpha0Vec <- design$alpha0Vec
    } else {
        alpha0Vec <- rep(1, kMax - 1)
    }

    conditionalRejectionProbabilities <- rep(NA_real_, kMax)
    for (k in (1:min(kMax - 1, stageResults$stage))) {
        if (prod(stageResults$pValues[1:k]^weights[1:k]) <= criticalValues[k]) {
            conditionalRejectionProbabilities[k] <- 1
        } else {
            if (k < kMax - 1) {
                conditionalRejectionProbabilities[k] <- .getFisherCombinationSize(
                    kMax - k,
                    alpha0Vec[(k + 1):(kMax - 1)], (criticalValues[(k + 1):kMax] /
                        prod(stageResults$pValues[1:k]^weights[1:k]))^(1 / weights[k + 1]),
                    weights[(k + 2):kMax] / weights[k + 1]
                )
            } else {
                conditionalRejectionProbabilities[k] <- (criticalValues[kMax] /
                    prod(stageResults$pValues[1:k]^weights[1:k]))^(1 / weights[kMax])
            }
        }
    }

    if (design$bindingFutility) {
        for (k in (1:min(kMax - 1, stageResults$stage))) {
            if (stageResults$pValues[k] > alpha0Vec[k]) {
                conditionalRejectionProbabilities[k:stageResults$stage] <- 0
            }
        }
    }

    conditionalRejectionProbabilities[conditionalRejectionProbabilities >= 1] <- 1
    conditionalRejectionProbabilities[conditionalRejectionProbabilities < 0] <- NA_real_
    return(conditionalRejectionProbabilities)
}

#
# Get CRP based on Fisher combination test, tested through simulation
#
.getConditionalRejectionProbabilitiesFisherSimulated <- function(
        ...,
        stageResults,
        iterations = 0,
        seed = NA_real_) {
    .warnInCaseOfUnknownArguments(
        functionName =
            ".getConditionalRejectionProbabilitiesFisherSimulated", ignore = c("design", "simulateCRP"), ...
    )

    design <- stageResults$.design
    .assertIsTrialDesignFisher(design)
    .assertIsValidIterationsAndSeed(iterations, seed)

    criticalValues <- .getCriticalValues(design)
    alpha0Vec <- design$alpha0Vec
    weightsFisher <- stageResults$weightsFisher

    kMax <- design$kMax
    crpFisherSimulated <- rep(NA_real_, kMax)
    if (iterations > 0) {
        seed <- .setSeed(seed)
        if (kMax >= 2) {
            for (k in 1:min(kMax - 1, stageResults$stage)) {
                reject <- 0
                for (i in 1:iterations) {
                    reject <- reject + .getRejectValueCrpFisher(
                        kMax = kMax,
                        alpha0Vec = alpha0Vec, criticalValues = criticalValues,
                        weightsFisher = weightsFisher, k = k, stageResults = stageResults
                    )
                }
                crpFisherSimulated[k] <- reject / iterations
            }
        } else {
            warnResultUnavailable("Simulation of CRP Fisher stopped: 'kMax' must be >= 2",
                diagnosticId = "analysis.conditional_rejection_simulation_requires_fisher"
            )
        }
    }

    return(list(
        crpFisherSimulated = crpFisherSimulated,
        iterations = iterations,
        seed = seed
    ))
}

#'
#' @title
#' Get Conditional Rejection Probabilities
#'
#' @description
#' Calculates the conditional rejection probabilities (CRP) for given test results.
#'
#' @inheritParams param_stageResults
#' @param ... Further (optional) arguments to be passed:
#' \describe{
#'   \item{\code{iterations}}{Iterations for simulating the conditional
#'       rejection probabilities for Fisher's combination test.
#'       For checking purposes, it can be estimated via simulation with
#'       specified \code{iterations}.}
#'   \item{\code{seed}}{Seed for simulating the conditional rejection probabilities
#'       for Fisher's combination test. See above, default is a random seed.}
#' }
#'
#' @details
#' The conditional rejection probability is the probability, under H0, to reject H0
#' in one of the subsequent (remaining) stages.
#' The probability is calculated using the specified design. For testing rates and the
#' survival design, the normal approximation is used, i.e., it is calculated with the
#' use of the prototype case testing a mean for normally distributed data with known variance.
#'
#' The conditional rejection probabilities are provided up to the specified stage.
#'
#' For Fisher's combination test, you can check the validity of the CRP calculation via simulation.
#'
#' @return Returns a \code{\link[base]{numeric}} vector of length \code{kMax} or in case of multi-arm stage results
#' a \code{\link[base]{matrix}} (each column represents a stage, each row a comparison)
#' containing the conditional rejection probabilities.
#'
#' @family analysis functions
#'
#' @template examples_get_conditional_rejection_probabilities
#'
#' @export
#'
getConditionalRejectionProbabilities <- function(stageResults, ...) {
    stageResults <- .getStageResultsObject(stageResults,
        functionName = "getConditionalRejectionProbabilities", ...
    )

    if (.isEnrichmentStageResults(stageResults)) {
        return(.getConditionalRejectionProbabilitiesEnrichment(stageResults = stageResults, ...))
    }

    if (.isMultiArmStageResults(stageResults)) {
        return(.getConditionalRejectionProbabilitiesMultiArm(stageResults = stageResults, ...))
    }

    .assertIsStageResults(stageResults)

    if (.isTrialDesignInverseNormalOrGroupSequential(stageResults$.design)) {
        return(.getConditionalRejectionProbabilitiesInverseNormalorGroupSequential(
            stageResults = stageResults, ...
        ))
    }

    if (.isTrialDesignFisher(stageResults$.design)) {
        simulateCRP <- .getOptionalArgument("simulateCRP", ...)
        if (!is.null(simulateCRP) && isTRUE(simulateCRP)) {
            iterations <- .getOptionalArgument("iterations", ...)
            if (!is.null(iterations) && iterations > 0) {
                return(.getConditionalRejectionProbabilitiesFisherSimulated(
                    stageResults = stageResults, ...
                ))
            }
        }
        return(.getConditionalRejectionProbabilitiesFisher(
            stageResults = stageResults, ...
        ))
    }

    .stopWithWrongDesignMessage(stageResults$.design,
        inclusiveConditionalDunnett = .isMultiArmStageResults(stageResults)
    )
}

#'
#' @title
#' Find the Three Roots for Stage-Wise Final Inference
#'
#' @description
#' Inverts the stage-wise ordering probability at the stopping look for the
#' lower confidence limit, median-unbiased estimate, and upper confidence limit.
#'
#' @param design The group sequential or inverse normal design.
#' @param stageResults The observed stage results.
#' @param finalStage The stopping look.
#' @param firstParameterName The stage-result field containing the observed
#'   cumulative p-value or combination statistic.
#' @param tolerance The numerical tolerance for root finding.
#'
#' @return A numeric vector containing the lower, median, and upper roots, in
#'   that order, on the solver scale.
#'
#' @noRd
#'
.getStageWiseConfidenceLimits <- function(design, stageResults, finalStage, firstParameterName, tolerance) {
    if (.isTrialDesignInverseNormal(design) && design$kMax > 2 && !.isNoEarlyEfficacy(design)) {
        # Wassmer and Brannath (2025), Section 10.4, p. 323, state this caveat for
        # rpact's stage-wise final interval in a three-stage inverse normal
        # example. See also Section 9.4 for the limits of exact intervals for
        # multistage combination tests and alternative constructions.
        .rpactMessage(
            "Calculation of final confidence interval performed for kMax = ",
            design$kMax,
            " (for kMax > 2, it is theoretically shown that it is valid only ",
            "if no sample size change was performed)"
        )
    }
    return(vapply(
        c("finalConfidenceIntervalGeneralLower", "medianUnbiasedGeneral", "finalConfidenceIntervalGeneralUpper"),
        function(case) {
            return(.getDecisionMatrixRoot(
                design = design,
                stage = finalStage,
                stageResults = stageResults,
                tolerance = tolerance,
                firstParameterName = firstParameterName,
                case = case
            ))
        },
        numeric(1),
        USE.NAMES = FALSE
    ))
}

#'
#' @title
#' Calculate Inverse Normal Boundary Shifts for Means
#'
#' @description
#' Combines the independent stage shifts on the standardized effect scale.
#'
#' @param weights Inverse normal combination weights through the stopping look.
#' @param stageShifts Stage shifts per unit standardized effect.
#'
#' @return Boundary shifts at successive looks.
#'
#' @noRd
#'
.getInverseNormalMeansShift <- function(weights, stageShifts) {
    return(cumsum(weights * stageShifts) / sqrt(cumsum(weights^2)))
}

#'
#' @title
#' Invert a Stage-Wise Ordering Probability
#'
#' @description
#' Varies the candidate effect and shifts the decision boundaries on the
#' normal scale until the probability reaches the requested tail level.
#'
#' @param ... Reserved for optional arguments.
#' @param design The group sequential or inverse normal design.
#' @param stage The stopping look.
#' @param stageResults The observed stage results.
#' @param tolerance The numerical tolerance for root finding.
#' @param firstParameterName The stage-result field containing the observed
#'   cumulative p-value or combination statistic.
#' @param case The lower limit, upper limit, or median-unbiased estimate to invert.
#'
#' @return A numeric root on the solver scale, or `NA` if unavailable.
#'
#' @details
#' For group sequential general estimates, the solver scale uses the
#' cumulative standard error at the stopping look as its unit. For inverse
#' normal general estimates, the solver uses the boundary shift at the stopping
#' look as its unit. The caller converts the root to effect units.
#'
#' @noRd
#'
.getDecisionMatrixRoot <- function(
        ...,
        design,
        stage,
        stageResults,
        tolerance,
        firstParameterName,
        case = c(
            "finalConfidenceIntervalGeneralLower",
            "finalConfidenceIntervalGeneralUpper",
            "medianUnbiasedGeneral"
        )) {
    case <- match.arg(case)
    generalEstimates <- stageResults$isDatasetGeneral()
    inverseNormalGeneral <- generalEstimates && .isTrialDesignInverseNormal(design)
    looks <- seq_len(stage)
    firstValue <- stageResults[[firstParameterName]][stage]
    if (.isTrialDesignGroupSequential(design)) {
        firstValue <- .getOneMinusQNorm(firstValue)
    }

    solverScale <- 1
    lower <- -C_UPPER_BOUNDS_DEFAULT
    upper <- C_UPPER_BOUNDS_DEFAULT
    if (generalEstimates) {
        if (.isTrialDesignGroupSequential(design)) {
            if (is.infinite(stageResults$overallDegreesOfFreedom[stage])) {
                # With a normal reference, use the signed statistic directly
                # to avoid loss of precision from converting through a p-value.
                directionSign <- ifelse(isFALSE(stageResults$directionUpper), -1, 1)
                firstValue <- directionSign * stageResults$overallTestStatistics[stage]
            }
            # On the normal scale, shifts across looks are proportional to sqrt(information).
            informationScale <- sqrt(design$informationRates[looks] / design$informationRates[stage])
        } else {
            dataInput <- stageResults$getDataInput()
            standardErrors <- dataInput$getStandardErrorsUpTo(stage)
            # Scale the solver so its tolerance is independent of the effect units.
            solverScale <- max(standardErrors)
            informationScale <- .getInverseNormalMeansShift(
                stageResults$weightsInverseNormal[looks], solverScale / standardErrors
            )
            # Include the shift that centers the observed stopping statistic.
            center <- firstValue / informationScale[stage]
            lower <- min(0, center) - C_UPPER_BOUNDS_DEFAULT
            upper <- max(0, center) + C_UPPER_BOUNDS_DEFAULT
        }
        if (!inverseNormalGeneral) {
            # Widen the search interval around the observed stopping statistic.
            lower <- min(lower, firstValue - C_UPPER_BOUNDS_DEFAULT)
            upper <- max(upper, firstValue + C_UPPER_BOUNDS_DEFAULT)
        }
    } else if (firstValue >= C_UPPER_BOUNDS_DEFAULT) {
        return(NA_real_)
    }

    result <- .getOneDimensionalRoot(
        function(theta) {
            if (design$bindingFutility) {
                row1part1 <- .getFutilityBounds(design, 1:(stage - 1))
            } else {
                row1part1 <- rep(C_FUTILITY_BOUNDS_DEFAULT, stage - 1)
            }
            row1part2 <- C_FUTILITY_BOUNDS_DEFAULT
            if (generalEstimates && !inverseNormalGeneral) {
                row1part1[row1part1 == C_FUTILITY_BOUNDS_DEFAULT] <- -Inf
                row1part2 <- -Inf
            }
            row2part1 <- .getCriticalValues(design, 1:(stage - 1))
            row2part2 <- firstValue

            if (generalEstimates) {
                row1part3 <- theta * informationScale
            } else if (.isTrialDesignGroupSequential(design)) {
                if (stageResults$isDatasetSurvival()) {
                    row1part3 <- theta * sqrt(design$informationRates[1:stage] /
                        design$informationRates[stage]) *
                        sqrt(stageResults$overallEvents[stage])
                } else {
                    if (stageResults$isOneSampleDataset()) {
                        row1part3 <- theta * sqrt(design$informationRates[1:stage] /
                            design$informationRates[stage]) *
                            sqrt(stageResults$overallSampleSizes[stage])
                    }

                    if (stageResults$isTwoSampleDataset()) {
                        row1part3 <- theta * sqrt(design$informationRates[1:stage] /
                            design$informationRates[stage]) /
                            sqrt(1 / stageResults$overallSampleSizes1[stage] + 1 /
                                stageResults$overallSampleSizes2[stage])
                    }
                }
            } else if (.isTrialDesignInverseNormal(design)) {
                if (stageResults$isDatasetSurvival()) {
                    events <- stageResults$getDataInput()$getEventsUpTo(stage)
                    adjInfRate <- cumsum(stageResults$weightsInverseNormal[1:stage] * sqrt(events[1:stage])) /
                        sqrt(cumsum(stageResults$weightsInverseNormal[1:stage]^2))
                } else {
                    if (stageResults$isOneSampleDataset()) {
                        sampleSizes <- stageResults$getDataInput()$getSampleSizesUpTo(stage)
                        adjInfRate <- .getInverseNormalMeansShift(
                            stageResults$weightsInverseNormal[looks], sqrt(sampleSizes[looks])
                        )
                    }

                    if (stageResults$isTwoSampleDataset()) {
                        sampleSizes1 <- stageResults$getDataInput()$getSampleSizesUpTo(stage, 1)
                        sampleSizes2 <- stageResults$getDataInput()$getSampleSizesUpTo(stage, 2)
                        adjInfRate <- cumsum(stageResults$weightsInverseNormal[1:stage] /
                            sqrt(1 / sampleSizes1[1:stage] + 1 / sampleSizes2[1:stage])) /
                            sqrt(cumsum(stageResults$weightsInverseNormal[1:stage]^2))
                    }
                }
                row1part3 <- theta * adjInfRate
            }
            row2part3 <- row1part3

            row1 <- c(row1part1, row1part2) - row1part3
            row2 <- c(row2part1, row2part2) - row2part3

            decisionMatrix <- matrix(c(row1, row2), nrow = 2, byrow = TRUE)

            probs <- .getGroupSequentialProbabilities(
                decisionMatrix = decisionMatrix,
                informationRates = design$informationRates[1:stage]
            )

            if (case == "finalConfidenceIntervalGeneralLower") {
                return(sum(probs[3, ] - probs[2, ]) - design$alpha / design$sided)
            } else if (case == "finalConfidenceIntervalGeneralUpper") {
                return(1 - sum(probs[3, ] - probs[2, ]) - design$alpha / design$sided)
            } else if (case == "medianUnbiasedGeneral") {
                return(sum(probs[3, ] - probs[2, ]) - 0.50)
            } else {
                stopRuntimeIssue("'case' = ", .vQuote(case), " is not implemented",
                    functionName = ".getDecisionMatrixRoot",
                    parameter = "case", value = case
                )
            }
        },
        lower = lower,
        upper = upper,
        tolerance = tolerance,
        callingFunctionInformation = ".getDecisionMatrixRoot"
    )
    return(result * solverScale)
}
