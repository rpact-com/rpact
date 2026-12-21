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

.getSimulationMeansStageSubjects <- function(
        ...,
        stage,
        meanRatio,
        thetaH0,
        groups,
        plannedSubjects,
        allocationRatioPlanned,
        minNumberOfSubjectsPerStage,
        maxNumberOfSubjectsPerStage,
        sampleSizesPerStage,
        thetaH1,
        stDevH1,
        conditionalPower,
        conditionalCriticalValue) {
    if (is.na(conditionalPower)) {
        return(plannedSubjects[stage] - plannedSubjects[stage - 1])
    }

    if (groups == 1) {
        thetaStandardized <- thetaH1 / stDevH1
    } else {
        thetaH0 <- ifelse(meanRatio, thetaH0, 1)
        r <- allocationRatioPlanned[stage]
        thetaStandardized <- thetaH1 / sqrt(stDevH1[1]^2 * (1 + r) / r + thetaH0^2 * stDevH1[2]^2 * (1 + r))
    }

    stageSubjects <- (max(0, conditionalCriticalValue + .getQNorm(conditionalPower)))^2 /
        (max(1e-12, thetaStandardized))^2

    stageSubjects <- min(
        max(minNumberOfSubjectsPerStage[stage], stageSubjects), maxNumberOfSubjectsPerStage[stage]
    )

    return(stageSubjects)
}

#' @title
#' Get Simulation Means
#'
#' @description
#' Returns the simulated power, stopping probabilities, conditional power, and expected sample size
#' for testing means in a one or two treatment groups testing situation.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_groups
#' @inheritParams param_varianceMethod
#' @param normalApproximation The type of computation of the p-values. Default is \code{TRUE},
#'        i.e., normally distributed test statistics are generated.
#'        If \code{FALSE}, the t test is used for calculating the p-values,
#'        i.e., t distributed test statistics are generated.
#' @param meanRatio If \code{TRUE}, the design characteristics for
#'        one-sided testing of H0: \code{mu1 / mu2 = thetaH0} are simulated, default is \code{FALSE}.
#' @inheritParams param_thetaH0
#' @inheritParams param_alternative_simulation
#' @inheritParams param_stDevSimulation
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_plannedSubjects
#' @inheritParams param_minNumberOfSubjectsPerStage
#' @inheritParams param_maxNumberOfSubjectsPerStage
#' @inheritParams param_conditionalPowerSimulation
#' @inheritParams param_thetaH1
#' @inheritParams param_stDevH1
#' @inheritParams param_maxNumberOfIterations
#' @inheritParams param_calcSubjectsFunction
#' @inheritParams param_seed
#' @inheritParams param_three_dots
#' @inheritParams param_showStatistics
#'
#' @details
#' For two-sample t simulations, \code{varianceMethod = "legacy"} uses the
#' noncentral t simulation and effect estimation from rpact <= 5.0.0 to reproduce
#' historical results. With unequal standard deviations, this is a distributional
#' approximation. The legacy method does not support plan-dependent futility scales.
#'
#' At given design the function simulates the power, stopping probabilities, conditional power, and expected
#' sample size at given number of subjects and parameter configuration.
#' Additionally, an allocation ratio = n1/n2 can be specified where n1 and n2 are the number
#' of subjects in the two treatment groups.
#'
#' For one-sided designs with manual, non-binding futility and normal approximation,
#' limits on the \code{"treatmentEffect"} or \code{"effectEstimate"} scale are
#' converted using the planned information at each interim for fixed cohort sizes.
#' The resulting \code{futilityBoundsZValueScale} applies to every alternative and iteration.
#' With unknown variance, group sequential and inverse normal designs support fixed planned sample sizes
#' for one-sample means and two-sample mean differences or ratios. Group sequential designs require
#' a fixed allocation ratio. Inverse normal designs also allow a prespecified ratio for each cohort,
#' including under sample size reassessment. For two-sample mean ratios, both scales
#' use the variance of the null contrast, weighting the control variance by the squared null ratio.
#' By default, unequal planned standard deviations select Welch's test, including
#' designs with explicit Z boundaries. Each group's mean and residual sum of squares
#' are simulated separately. The test uses observed Welch-Satterthwaite degrees of
#' freedom, while the treatment-effect limits use the planned standard deviations.
#' Welch-Satterthwaite p-values are approximate in finite samples, including with
#' adaptive sample size reassessment.
#' Welch simulation requires more than one subject per group in each cohort.
#' With explicit \code{"pooled"}, each group is sampled with its own standard deviation.
#' The t test pools the observed residual sums of squares on the original outcome scale.
#' Treatment-effect limits use the expected pooled variance and the pooled degrees of freedom.
#' Wald effect-estimate limits use the planned group-specific variances.
#' Group sizes follow the planned allocation ratio without rounding.
#' Treatment-effect limits use the cumulative planned sample size for the Student t to Z
#' transformation by default. Inverse normal designs also support stagewise t to Z conversion
#' using the prespecified combination weights. Null-centered effect estimates use the Wald transformation.
#' With sample size reassessment in an inverse normal design, each reached interim uses
#' the cohort sizes chosen on that path and the planned standard deviations. For pooled and
#' Welch t-tests of mean ratios, both scales use the null-contrast variance at those sizes. Under normal
#' approximation the original design weights combine the stage information for both scales.
#' The directed Z boundary is determined before generating the new
#' observations. Read \code{getData(simulation)$futilityBoundZValue} for the applied value;
#' it is NA at disabled or final analyses. A common \code{futilityBoundsZValueScale} is
#' not applicable. Explicit Z boundaries remain fixed under reassessment.
#'
#' The definition of \code{thetaH1} makes only sense if \code{kMax} > 1
#' and if \code{conditionalPower}, \code{minNumberOfSubjectsPerStage}, and
#' \code{maxNumberOfSubjectsPerStage} (or \code{calcSubjectsFunction}) are defined.
#'
#' \code{calcSubjectsFunction}\cr
#' This function returns the number of subjects at given conditional power and conditional critical value for specified
#' testing situation. The function might depend on variables
#' \code{stage},
#' \code{meanRatio},
#' \code{thetaH0},
#' \code{groups},
#' \code{plannedSubjects},
#' \code{sampleSizesPerStage},
#' \code{directionUpper},
#' \code{allocationRatioPlanned},
#' \code{minNumberOfSubjectsPerStage},
#' \code{maxNumberOfSubjectsPerStage},
#' \code{conditionalPower},
#' \code{conditionalCriticalValue},
#' \code{thetaH1}, and
#' \code{stDevH1}.
#' The function has to contain the three-dots argument '...' (see examples).
#'
#' @section Simulation Data:
#' The summary statistics "Simulated data" contains the following parameters: median [range]; mean +/-sd\cr
#'
#' \code{$show(showStatistics = FALSE)} or \code{$setShowStatistics(FALSE)} can be used to disable
#' the output of the aggregated simulated data.\cr
#'
#' Example 1: \cr
#' \code{simulationResults <- getSimulationMeans(plannedSubjects = 40)} \cr
#' \code{simulationResults$show(showStatistics = FALSE)}\cr
#'
#' Example 2: \cr
#' \code{simulationResults <- getSimulationMeans(plannedSubjects = 40)} \cr
#' \code{simulationResults$setShowStatistics(FALSE)}\cr
#' \code{simulationResults}\cr
#'
#' \code{\link[=getData]{getData()}} can be used to get the aggregated simulated data from the
#' object as \code{\link[base]{data.frame}}. The data frame contains the following columns:
#' \enumerate{
#'   \item \code{iterationNumber}: The number of the simulation iteration.
#'   \item \code{stageNumber}: The stage.
#'   \item \code{alternative}: The alternative hypothesis value.
#'   \item \code{numberOfSubjects}: The number of subjects under consideration when the
#'         (interim) analysis takes place.
#'   \item \code{rejectPerStage}: 1 if null hypothesis can be rejected, 0 otherwise.
#'   \item \code{futilityPerStage}: 1 if study should be stopped for futility, 0 otherwise.
#'   \item \code{testStatistic}: The test statistic that is used for the test decision,
#'         depends on which design was chosen (group sequential, inverse normal, or Fisher's combination test).
#'   \item \code{testStatisticsPerStage}: The test statistic for each stage if only data from
#'         the considered stage is taken into account.
#'   \item \code{effectEstimate}: Overall simulated standardized effect estimate.
#'   \item \code{trialStop}: \code{TRUE} if study should be stopped for efficacy or futility or final stage, \code{FALSE} otherwise.
#'   \item \code{conditionalPowerAchieved}: The conditional power for the subsequent stage of the trial for
#'         selected sample size and effect. The effect is either estimated from the data or can be
#'         user defined with \code{thetaH1}.
#' }
#'
#' @template return_object_simulation_results
#' @template how_to_get_help_for_generics
#'
#' @template examples_get_simulation_means
#'
#' @export
#'
getSimulationMeans <- function(
        design = NULL,
        ...,
        groups = 2L,
        normalApproximation = TRUE,
        meanRatio = FALSE,
        thetaH0 = ifelse(meanRatio, 1, 0),
        alternative = seq(0, 1, 0.2), # C_ALTERNATIVE_POWER_SIMULATION_DEFAULT
        stDev = 1, # C_STDEV_DEFAULT
        plannedSubjects = NA_real_,
        directionUpper = NA, # C_DIRECTION_UPPER_DEFAULT
        allocationRatioPlanned = NA_real_,
        minNumberOfSubjectsPerStage = NA_real_,
        maxNumberOfSubjectsPerStage = NA_real_,
        conditionalPower = NA_real_,
        thetaH1 = NA_real_,
        stDevH1 = NA_real_,
        maxNumberOfIterations = NA_integer_, # C_MAX_SIMULATION_ITERATIONS_DEFAULT
        seed = NA_real_,
        calcSubjectsFunction = NULL,
        showStatistics = FALSE,
        varianceMethod = "auto") {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "simulation", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSimulationMeans",
            ignore = c(
                .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(design, powerCalculationEnabled = TRUE),
                "showStatistics"
            ), ...
        )
    } else {
        .assertIsTrialDesignInverseNormalOrGroupSequentialOrFisherOrFixed(design)
        .warnInCaseOfUnknownArguments(functionName = "getSimulationMeans", ignore = c("showStatistics"), ...)
        .warnInCaseOfTwoSidedPowerArgument(...)
        design <- .resetPipeOperatorQueue(design)
    }
    .assertIsSingleNumber(thetaH0, "thetaH0")
    if (meanRatio) {
        .assertIsInOpenInterval(thetaH0, "thetaH0",
            lower = 0, upper = NULL, naAllowed = TRUE
        )
        .assertIsInOpenInterval(thetaH1, "thetaH1",
            lower = 0, upper = NULL, naAllowed = TRUE
        )
        if (identical(alternative, C_ALTERNATIVE_POWER_SIMULATION_DEFAULT)) {
            alternative <- C_ALTERNATIVE_POWER_SIMULATION_MEAN_RATIO_DEFAULT
        }
        .assertIsInOpenInterval(alternative, "alternative",
            lower = 0, upper = NULL, naAllowed = TRUE
        )
    }
    .assertIsValidGroupsParameter(groups)
    alternative <- .assertIsNumericVector(alternative, "alternative", naAllowed = FALSE)
    minNumberOfSubjectsPerStage <- .assertIsNumericVector(
        minNumberOfSubjectsPerStage, "minNumberOfSubjectsPerStage",
        naAllowed = TRUE
    )
    maxNumberOfSubjectsPerStage <- .assertIsNumericVector(
        maxNumberOfSubjectsPerStage, "maxNumberOfSubjectsPerStage",
        naAllowed = TRUE
    )
    .assertIsSingleNumber(conditionalPower, "conditionalPower", naAllowed = TRUE)
    .assertIsInOpenInterval(conditionalPower, "conditionalPower",
        lower = 0, upper = 1, naAllowed = TRUE
    )
    .assertIsSingleNumber(thetaH1, "thetaH1", naAllowed = TRUE)
    stDevH1 <- .assertIsValidStandardDeviation(stDevH1, groups = groups, name = "stDevH1", naAllowed = TRUE)
    allocationRatioPlanned <- .assertIsNumericVector(allocationRatioPlanned, "allocationRatioPlanned", naAllowed = TRUE)
    .assertIsInOpenInterval(allocationRatioPlanned, "allocationRatioPlanned",
        lower = 0, upper = C_ALLOCATION_RATIO_MAXIMUM, naAllowed = TRUE
    )
    stDev <- .assertIsValidStandardDeviation(stDev, groups = groups)
    .assertIsSingleLogical(showStatistics, "showStatistics", naAllowed = FALSE)
    .assertIsSingleLogical(normalApproximation, "normalApproximation", naAllowed = FALSE)
    .assertIsValidPlannedSubjectsOrEvents(design, plannedSubjects, parameterName = "plannedSubjects")

    resolveFutilityBounds <- !is.null(design$futilityBoundsScale) &&
        design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES
    if (resolveFutilityBounds && identical(varianceMethod, "legacy")) {
        stopConflictingArguments(
            "'varianceMethod' = 'legacy' is unavailable with plan-dependent futility bounds.",
            functionName = "getSimulationMeans",
            parameter = "varianceMethod",
            value = varianceMethod,
            constraint = "legacy simulation requires a design-resolved futility scale",
            relatedParameter = "futilityBoundsScale",
            relatedValue = design$futilityBoundsScale,
            diagnosticId = "simulation.means_legacy_futility_scale"
        )
    }
    if (resolveFutilityBounds) {
        design <- design$clone(deep = TRUE)
    }
    simulationResults <- SimulationResultsMeans$new(design, showStatistics = showStatistics)
    
    directionUpper <- .setDirectionUpper(
        simulationResults,
        design,
        directionUpper,
        objectType = "power",
        endpoint = "means",
        userFunctionCallEnabled = TRUE)

    maxNumberOfIterations <- .setMaxNumberOfIterations(simulationResults, maxNumberOfIterations)
    .validateAndSetSeed(simulationResults, seed)

    if (design$sided == 2) {
        stopIllegalArgument("only one-sided case is implemented for the simulation design",
            functionName = "getSimulationMeans",
            diagnosticId = "validation.one_sided_procedure_required"
        )
    }

    if (groups == 1L) {
        if (isTRUE(meanRatio)) {
            warnArgumentIgnored("'meanRatio' (", meanRatio, ") will be ignored ",
                "because it is not applicable for 'groups' = 1",
                parameter = "meanRatio",
                value = meanRatio,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "groups must be 2",
                diagnosticId = "planning.two_group_argument_ignored"
            )
        }
        if (!is.na(allocationRatioPlanned)) {
            warnArgumentIgnored("'allocationRatioPlanned' (", allocationRatioPlanned,
                ") will be ignored because it is not applicable for 'groups' = 1",
                parameter = "allocationRatioPlanned",
                value = allocationRatioPlanned,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "groups must be 2",
                diagnosticId = "planning.two_group_argument_ignored"
            )
            simulationResults$allocationRatioPlanned <- NA_real_
        }
        simulationResults$.setParameterType("allocationRatioPlanned", C_PARAM_NOT_APPLICABLE)
    } else {
        if (anyNA(allocationRatioPlanned)) {
            allocationRatioPlanned <- C_ALLOCATION_RATIO_DEFAULT
        }

        if (length(allocationRatioPlanned) == 1) {
            allocationRatioPlanned <- rep(allocationRatioPlanned, design$kMax)
        } else if (length(allocationRatioPlanned) != design$kMax) {
            stopIllegalArgument(
                "'allocationRatioPlanned' (", .arrayToString(allocationRatioPlanned), ") ",
                "must have length 1 or ",
                design$kMax, " (kMax)",
                functionName = "getSimulationMeans",
                parameter = "allocationRatioPlanned",
                value = allocationRatioPlanned
            )
        }

        if (length(unique(allocationRatioPlanned)) == 1) {
            .setValueAndParameterType(
                simulationResults, "allocationRatioPlanned",
                allocationRatioPlanned[1],
                defaultValue = 1
            )
        } else {
            .setValueAndParameterType(
                simulationResults, "allocationRatioPlanned",
                allocationRatioPlanned,
                defaultValue = rep(1, design$kMax)
            )
        }
    }

    thetaH1 <- .ignoreParameterIfNotUsed(
        "thetaH1", thetaH1, design$kMax > 1,
        "design is fixed ('kMax' = 1)", "Assumed effect"
    )
    stDevH1 <- .ignoreParameterIfNotUsed(
        "stDevH1", stDevH1, design$kMax > 1,
        "design is fixed ('kMax' = 1)", "Assumed effect"
    )
    if (is.na(conditionalPower) && is.null(calcSubjectsFunction) && !all(is.na(stDevH1))) {
        warnArgumentIgnored("'stDevH1' (", .arrayToString(stDevH1), ") will be ignored ",
            "because neither 'conditionalPower' nor ",
            "'calcSubjectsFunction' is defined",
            parameter = "stDevH1",
            value = stDevH1,
            diagnosticId = "simulation.argument_requires_subject_reassessment"
        )
    }
    conditionalPower <- .ignoreParameterIfNotUsed(
        "conditionalPower",
        conditionalPower, design$kMax > 1, "design is fixed ('kMax' = 1)"
    )
    minNumberOfSubjectsPerStage <- .ignoreParameterIfNotUsed(
        "minNumberOfSubjectsPerStage",
        minNumberOfSubjectsPerStage, design$kMax > 1, "design is fixed ('kMax' = 1)"
    )
    maxNumberOfSubjectsPerStage <- .ignoreParameterIfNotUsed(
        "maxNumberOfSubjectsPerStage",
        maxNumberOfSubjectsPerStage, design$kMax > 1, "design is fixed ('kMax' = 1)"
    )
    minNumberOfSubjectsPerStage <- .assertIsValidNumberOfSubjectsPerStage(minNumberOfSubjectsPerStage,
        "minNumberOfSubjectsPerStage", plannedSubjects, conditionalPower, calcSubjectsFunction, design$kMax,
        endpoint = "means"
    )
    maxNumberOfSubjectsPerStage <- .assertIsValidNumberOfSubjectsPerStage(maxNumberOfSubjectsPerStage,
        "maxNumberOfSubjectsPerStage", plannedSubjects, conditionalPower, calcSubjectsFunction, design$kMax,
        endpoint = "means"
    )

    if (design$kMax > 1) {
        if (!normalApproximation) {
            if (!all(is.na(minNumberOfSubjectsPerStage)) && (any(minNumberOfSubjectsPerStage < groups * 2))) {
                stopIllegalArgument("minNumberOfSubjectsPerStage not correctly specified",
                    functionName = "getSimulationMeans"
                )
            }
        }
        if (any(maxNumberOfSubjectsPerStage - minNumberOfSubjectsPerStage < 0) &&
                !all(is.na(maxNumberOfSubjectsPerStage - minNumberOfSubjectsPerStage))) {
            stopIllegalArgument(
                "'maxNumberOfSubjectsPerStage' (", .arrayToString(maxNumberOfSubjectsPerStage),
                ") must be not smaller than minNumberOfSubjectsPerStage' (",
                .arrayToString(minNumberOfSubjectsPerStage), ")",
                functionName = "getSimulationMeans",
                parameter = "maxNumberOfSubjectsPerStage",
                value = maxNumberOfSubjectsPerStage,
                diagnosticId = "simulation.subject_bounds_inverted"
            )
        }
        .setValueAndParameterType(
            simulationResults, "minNumberOfSubjectsPerStage",
            minNumberOfSubjectsPerStage, NA_real_
        )
        .setValueAndParameterType(
            simulationResults, "maxNumberOfSubjectsPerStage",
            maxNumberOfSubjectsPerStage, NA_real_
        )
    }
    if (!is.na(conditionalPower) && design$kMax == 1) {
        warnArgumentIgnoredFixedDesign("conditionalPower")
    }
    if (!is.null(calcSubjectsFunction) && design$kMax == 1) {
        warnArgumentIgnoredFixedDesign("calcSubjectsFunction")
    }

    if (is.na(conditionalPower) && is.null(calcSubjectsFunction)) {
        if (length(minNumberOfSubjectsPerStage) != 1 ||
                !is.na(minNumberOfSubjectsPerStage)) {
            warnArgumentIgnored("'minNumberOfSubjectsPerStage' (",
                .arrayToString(minNumberOfSubjectsPerStage), ") ",
                "will be ignored because neither 'conditionalPower' nor ",
                "'calcSubjectsFunction' is defined",
                parameter = "minNumberOfSubjectsPerStage",
                value = minNumberOfSubjectsPerStage,
                diagnosticId = "simulation.argument_requires_subject_reassessment"
            )
            simulationResults$minNumberOfSubjectsPerStage <- NA_real_
        }
        if (length(maxNumberOfSubjectsPerStage) != 1 ||
                !is.na(maxNumberOfSubjectsPerStage)) {
            warnArgumentIgnored("'maxNumberOfSubjectsPerStage' (",
                .arrayToString(maxNumberOfSubjectsPerStage), ") ",
                "will be ignored because neither 'conditionalPower' nor ",
                "'calcSubjectsFunction' is defined",
                parameter = "maxNumberOfSubjectsPerStage",
                value = maxNumberOfSubjectsPerStage,
                diagnosticId = "simulation.argument_requires_subject_reassessment"
            )
            simulationResults$maxNumberOfSubjectsPerStage <- NA_real_
        }
    }

    simulationResults$.setParameterType(
        "calcSubjectsFunction",
        ifelse(design$kMax == 1, C_PARAM_NOT_APPLICABLE,
            ifelse(!is.null(calcSubjectsFunction) && design$kMax > 1,
                C_PARAM_USER_DEFINED, C_PARAM_DEFAULT_VALUE
            )
        )
    )

    effect <- alternative - thetaH0
    simulationResults$effect <- effect
    simulationResults$.setParameterType(
        "effect",
        ifelse(thetaH0 == 0, C_PARAM_NOT_APPLICABLE, C_PARAM_DERIVED)
    )

    .setValueAndParameterType(simulationResults, "normalApproximation", normalApproximation, TRUE)
    .setValueAndParameterType(simulationResults, "meanRatio", meanRatio, FALSE)
    .setValueAndParameterType(simulationResults, "thetaH0", thetaH0, ifelse(meanRatio, 1, 0))
    .setValueAndParameterType(
        simulationResults, "alternative",
        alternative, C_ALTERNATIVE_POWER_SIMULATION_DEFAULT
    )
    .setValueAndParameterType(simulationResults, "stDev", stDev, C_STDEV_DEFAULT)
    .setValueAndParameterType(simulationResults, "groups", as.integer(groups), 2L)
    .setValueAndParameterType(
        simulationResults, "plannedSubjects",
        plannedSubjects, NA_real_
    )
    .setValueAndParameterType(simulationResults, "minNumberOfSubjectsPerStage",
        minNumberOfSubjectsPerStage, NA_real_,
        notApplicableIfNA = TRUE
    )
    .setValueAndParameterType(simulationResults, "maxNumberOfSubjectsPerStage",
        maxNumberOfSubjectsPerStage, NA_real_,
        notApplicableIfNA = TRUE
    )
    .setValueAndParameterType(simulationResults, "conditionalPower",
        conditionalPower, NA_real_,
        notApplicableIfNA = TRUE
    )
    .setValueAndParameterType(simulationResults, "thetaH1",
        thetaH1, NA_real_,
        notApplicableIfNA = TRUE
    )
    .setValueAndParameterType(simulationResults, "stDevH1",
        stDevH1, NA_real_,
        notApplicableIfNA = TRUE
    )

    .setMeansVarianceMethod(simulationResults, varianceMethod, "getSimulationMeans")
    reassessment <- !is.na(conditionalPower) || !is.null(calcSubjectsFunction)
    pooledGroups <- .usesHeterogeneousPooledMeans(simulationResults)
    if (pooledGroups && !.isTrialDesignInverseNormal(design) &&
            (reassessment || !.isTrialDesignInverseNormalOrGroupSequential(design))) {
        stopConflictingArguments(
            "With unequal stDev, pooled simulation requires an inverse normal design ",
            "or fixed cohorts in a fixed or group sequential design.",
            functionName = "getSimulationMeans", 
            parameter = "varianceMethod", 
            value = varianceMethod,
            relatedParameter = c("design", "stDev"), 
            relatedValue = list(design = .getClassName(design), stDev = stDev),
            constraint = "inverse normal design, or fixed cohorts in a fixed or group sequential design",
            context = list(reassessment = reassessment), diagnosticId = "simulation.means_pooled_design")
    }
    if (pooledGroups && !reassessment && !resolveFutilityBounds) {
        .assertMeansTSimulationStageSizes(simulationResults, "getSimulationMeans")
    }
    pathBounds <- resolveFutilityBounds && reassessment && .isTrialDesignInverseNormal(design)
    if (pathBounds && !normalApproximation) {
        .assertMeansTSimulationFutilitySupported(simulationResults, "getSimulationMeans", adaptive = TRUE)
    } else if (resolveFutilityBounds && !pathBounds) {
        .resolvePlanFutility(simulationResults, "getSimulationMeans")
    }

    if (.isTrialDesignFixed(design)) {
        designNumber <- 0L
    } else if (.isTrialDesignGroupSequential(design)) {
        designNumber <- 1L
    } else if (.isTrialDesignInverseNormal(design)) {
        designNumber <- 2L
    } else if (.isTrialDesignFisher(design)) {
        designNumber <- 3L
    } else {
        stopRuntimeIssue("design type ", sQuote(.getClassName(design)), " not supported",
            functionName = "getSimulationMeans",
            parameter = .getClassName(design)
        )
    }

    if (.isTrialDesignFisher(design)) {
        alpha0Vec <- design$alpha0Vec
        futilityBounds <- rep(NA_real_, design$kMax - 1)
    } else {
        alpha0Vec <- rep(NA_real_, design$kMax - 1)
        if (pathBounds) {
            futilityBounds <- design$futilityBounds
            if (design$futilityBoundsScale == "treatmentEffect") {
                futilityBounds <- (futilityBounds - thetaH0) * ifelse(directionUpper, 1, -1)
            }
            futilityBounds[which(!design$futilityStops)] <- NA_real_
        } else {
            futilityBounds <- .getFutilityBounds(design)
        }
    }

    if ((length(stDev) == 1) && (groups == 2)) {
        stDev <- rep(stDev, 2)
    }

    if ((length(stDevH1) == 1) && (groups == 2)) {
        stDevH1 <- rep(stDevH1, 2)
    }

    if (all(is.na(stDevH1))) {
        stDevH1 <- stDev
    }

    calcSubjectsFunctionList <- .getCalcSubjectsFunction(
        design = design,
        simulationResults = simulationResults,
        calcFunction = calcSubjectsFunction,
        expectedFunction = .getSimulationMeansStageSubjects
    )
    calcSubjectsFunctionType <- calcSubjectsFunctionList$calcSubjectsFunctionType
    calcSubjectsFunctionR <- calcSubjectsFunctionList$calcSubjectsFunctionR
    calcSubjectsFunctionCpp <- calcSubjectsFunctionList$calcSubjectsFunctionCpp

    useWelch <- .usesWelchMeansSimulation(simulationResults)
    if (identical(varianceMethod, "welch") && !useWelch) {
        stopConflictingArguments(
            "Welch simulation requires a fixed, group sequential or ",
            "inverse normal design with supported allocation and reassessment.",
            functionName = "getSimulationMeans", 
            parameter = "varianceMethod", 
            value = varianceMethod,
            relatedParameter = "design", 
            relatedValue = .getClassName(design),
            constraint = paste0("inverse normal design, fixed design or group sequential ",
                "design with fixed cohorts and constant allocation"),
            context = list(reassessment = reassessment, allocationRatioPlanned = allocationRatioPlanned),
            diagnosticId = "simulation.means_welch_design")
    }
    if (useWelch && !resolveFutilityBounds && !reassessment) {
        .assertWelchSimulationGroupSizes(simulationResults, "getSimulationMeans")
    }
    cppResult <- .getSimulationMeansLoopCpp(
        useWelch = useWelch, pooledGroups = pooledGroups,
        pathBounds = pathBounds,
        treatmentEffect = identical(design$futilityBoundsScale, "treatmentEffect"),
        stagewise = .usesStagewiseMeansConversion(simulationResults),
        alternative = alternative,
        kMax = design$kMax,
        maxNumberOfIterations = maxNumberOfIterations,
        designNumber = designNumber,
        informationRates = design$informationRates,
        futilityBounds = futilityBounds,
        alpha0Vec = alpha0Vec,
        criticalValues = .getCriticalValues(design),
        meanRatio = meanRatio,
        thetaH0 = thetaH0,
        stDev = stDev,
        groups = groups,
        normalApproximation = normalApproximation,
        plannedSubjects = plannedSubjects,
        directionUpper = directionUpper,
        allocationRatioPlanned = allocationRatioPlanned,
        minNumberOfSubjectsPerStage = minNumberOfSubjectsPerStage,
        maxNumberOfSubjectsPerStage = maxNumberOfSubjectsPerStage,
        conditionalPower = conditionalPower,
        thetaH1 = thetaH1,
        stDevH1 = stDevH1,
        calcSubjectsFunctionType = calcSubjectsFunctionType,
        calcSubjectsFunctionR = calcSubjectsFunctionR,
        calcSubjectsFunctionCpp = calcSubjectsFunctionCpp
    )

    sampleSizes <- cppResult$sampleSizes
    sampleSizes[is.na(sampleSizes)] <- 0

    simulationResults$iterations <- cppResult$iterations
    simulationResults$sampleSizes <- sampleSizes
    simulationResults$rejectPerStage <- cppResult$rejectPerStage
    simulationResults$overallReject <- cppResult$overallReject
    simulationResults$futilityPerStage <- cppResult$futilityPerStage
    simulationResults$futilityStop <- cppResult$futilityStop

    if (design$kMax > 1) {
        if (length(alternative) == 1) {
            simulationResults$earlyStop <- sum(cppResult$futilityPerStage) + 
                sum(cppResult$rejectPerStage[1:(design$kMax - 1)])
        } else {
            if (design$kMax > 2) {
                rejectPerStageColSum <- colSums(cppResult$rejectPerStage[1:(design$kMax - 1), ])
            } else {
                rejectPerStageColSum <- cppResult$rejectPerStage[1, ]
            }
            simulationResults$earlyStop <- colSums(cppResult$futilityPerStage) + rejectPerStageColSum
        }
        simulationResults$.setParameterType("earlyStop", C_PARAM_GENERATED)
        simulationResults$.setParameterType("futilityStop", C_PARAM_GENERATED)
    } else {
        simulationResults$earlyStop <- rep(0, length(alternative))
    }

    simulationResults$expectedNumberOfSubjects <- cppResult$expectedNumberOfSubjects
    simulationResults$conditionalPowerAchieved <- cppResult$conditionalPowerAchieved

    if (!all(is.na(simulationResults$conditionalPowerAchieved))) {
        simulationResults$.setParameterType("conditionalPowerAchieved", C_PARAM_GENERATED)
    }

    data <- cppResult$data
    if (pathBounds) {
        data$futilityBoundZValue <- cppResult$pathZ
    }
    data <- data[!is.na(data$alternative), ]
    if (designNumber != 3L) {
        data <- data[, colnames(data) != "pValue"]
    }
    data$trialStop <- as.logical(data$trialStop)
    simulationResults$.data <- data

    return(simulationResults)
}

#'
#' @title
#' Select Welch Means Simulation
#'
#' @description
#' Determines whether the simulation uses separate group variances and
#' Welch-Satterthwaite degrees of freedom.
#'
#' @param designPlan A means simulation result containing the design settings.
#'
#' @return TRUE when the supported simulation settings select Welch's method.
#'
#' @noRd
#'
.usesWelchMeansSimulation <- function(designPlan) {
    if (designPlan$normalApproximation || !.usesWelchDegreesOfFreedom(designPlan)) {
        return(FALSE)
    }
    if (.isTrialDesignFixed(designPlan$.design)) {
        return(TRUE)
    }
    return(.isTrialDesignInverseNormal(designPlan$.design) ||
        (.isTrialDesignGroupSequential(designPlan$.design) && is.na(designPlan$conditionalPower) &&
            !designPlan$isUserDefinedParameter("calcSubjectsFunction") && 
            length(unique(designPlan$allocationRatioPlanned)) == 1L))
}

.assertMeansTSimulationFutilitySupported <- function(designPlan, functionName, adaptive = FALSE) {
    design <- designPlan$.design
    if (!.isTrialDesignInverseNormalOrGroupSequential(design)) {
        stopConflictingArguments(
            "Unknown-variance simulation with effect-scale futility requires a group sequential or inverse normal design.",
            functionName = functionName, 
            parameter = "design", 
            value = .getClassName(design),
            relatedParameter = "normalApproximation", 
            relatedValue = FALSE,
            constraint = "group sequential or inverse normal design", 
            diagnosticId = "futility.simulation_means_t_design")
    }
    customFunction <- designPlan$isUserDefinedParameter("calcSubjectsFunction")
    if (!adaptive && (!is.na(designPlan$conditionalPower) || customFunction)) {
        stopConflictingArguments(
            "Unknown-variance simulation with effect-scale futility requires fixed plannedSubjects.",
            functionName = functionName, parameter = c("conditionalPower", "calcSubjectsFunction"),
            value = list(conditionalPower = designPlan$conditionalPower, 
                customFunction = customFunction),
            relatedParameter = "plannedSubjects", 
            relatedValue = designPlan$plannedSubjects,
            constraint = "fixed stage sizes without reassessment", 
            diagnosticId = "futility.simulation_means_t_fixed_sizes")
    }
    if (designPlan$groups == 2L && length(designPlan$allocationRatioPlanned) != 1L && !.isTrialDesignInverseNormal(design)) {
        stopConflictingArguments(
            "Group sequential two-group t simulation with effect-scale futility requires a fixed allocation ratio.",
            functionName = functionName, 
            parameter = "allocationRatioPlanned", 
            value = designPlan$allocationRatioPlanned,
            relatedParameter = "normalApproximation", 
            relatedValue = FALSE,
            constraint = "one fixed allocation ratio", 
            diagnosticId = "futility.simulation_means_t_fixed_allocation")
    }
    if (designPlan$groups == 2L && isTRUE(designPlan$meanRatio) && identical(design$futilityBoundsScale, "treatmentEffect")) {
        active <- is.na(design$futilityStops) | design$futilityStops
        .assertIsInOpenInterval(design$futilityBounds[active], "futilityBounds", lower = 0, upper = Inf)
    }
    if (adaptive) {
        # The simulation loop validates each chosen increment before generating that cohort.
        return(invisible(TRUE))
    }
    .assertMeansTSimulationStageSizes(designPlan, functionName)
}

.assertMeansTSimulationStageSizes <- function(designPlan, functionName) {
    increments <- diff(c(0, designPlan$plannedSubjects))
    invalid <- increments <= designPlan$groups
    if (designPlan$groups == 2L) {
        if (.usesWelchDegreesOfFreedom(designPlan)) {
            .assertWelchSimulationGroupSizes(designPlan, functionName)
        }
        sizes <- .getNumberOfSubjectsTwoSample(increments, designPlan$allocationRatioPlanned)
        invalid <- invalid | sizes$n1 < 1 | sizes$n2 < 1
    }
    if (any(invalid)) {
        stopIllegalArgument("Each stage increment requires positive t degrees of freedom and at least one subject per group.",
            functionName = functionName, parameter = "plannedSubjects", value = designPlan$plannedSubjects,
            relatedParameter = "groups", relatedValue = designPlan$groups,
            constraint = "stage size exceeds the number of groups with at least one subject per group",
            context = list(stages = which(invalid), 
                stageSizes = increments, 
                allocationRatioPlanned = designPlan$allocationRatioPlanned),
            diagnosticId = "futility.simulation_means_t_stage_sizes")
    }
}

.assertWelchSimulationGroupSizes <- function(designPlan, functionName) {
    counts <- .getNumberOfSubjectsTwoSample(diff(c(0, designPlan$plannedSubjects)), designPlan$allocationRatioPlanned)
    invalid <- counts$n1 <= 1 | counts$n2 <= 1
    if (any(invalid)) {
        stopConflictingArguments("Welch simulation requires more than one planned subject per group in every stage.",
            functionName = functionName, parameter = "plannedSubjects", value = designPlan$plannedSubjects,
            relatedParameter = "allocationRatioPlanned", relatedValue = designPlan$allocationRatioPlanned,
            constraint = "both planned group sizes strictly greater than one in every stage increment",
            context = list(stages = which(invalid), subjects1 = counts$n1, subjects2 = counts$n2),
            diagnosticId = "simulation.means_welch_stage_sizes")
    }
}
