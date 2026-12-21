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
NULL

.resolvePowerFutility <- function(designPlan, functionName) {
    .resolvePlanFutility(designPlan, functionName)
    designPlan$futilityBoundsPValueScale <- stats::pnorm(-designPlan$futilityBoundsZValueScale)
    designPlan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)
}

.assertPlanFutilityContinuationRegion <- function(designPlan, directed, functionName) {
    design <- designPlan$.design
    minimumGap <- 0.01
    critical <- .getCriticalValues(design, seq_len(nrow(directed)))
    violations <- which(!is.finite(directed) | directed > critical - minimumGap, arr.ind = TRUE)
    if (nrow(violations) == 0L) {
        return(invisible(NULL))
    }

    stage <- violations[, 1L]
    scenario <- violations[, 2L]
    labels <- .getFisherInformationSituationLabels(designPlan, ncol(directed))
    scenarioText <- paste("scenario", scenario)
    if (!is.null(labels)) {
        if (ncol(directed) == 1L && startsWith(labels, "common to all ")) {
            scenarioText <- rep(labels, length(stage))
        } else {
            scenarioText <- paste0(scenarioText, " (", labels[scenario], ")")
        }
    }
    upper <- .getDirectionUpper(designPlan, ncol(directed))[scenario]
    sign <- ifelse(upper, 1, -1)
    z <- directed[violations] * sign
    efficacy <- critical[stage] * sign
    scale <- design$futilityBoundsScale
    input <- design$futilityBounds[stage]
    requirement <- ifelse(is.finite(z),
        paste("futility Z must be at least", minimumGap, ifelse(upper, "below", "above"), "efficacy Z"),
        "the conversion must yield a finite futility Z"
    )
    details <- paste0(
        scenarioText, ", analysis ", stage, ": ", scale, " = ", input,
        ", futility Z = ", format(z, digits = 8, trim = TRUE),
        ", efficacy Z = ", format(efficacy, digits = 8, trim = TRUE), " (", requirement, ")."
    )
    stopIllegalArgument("'futilityBounds' (", .arrayToString(design$futilityBounds),
        ") on the '", scale, "' scale: ", paste(details, collapse = " "),
        functionName = functionName, parameter = "futilityBounds", value = design$futilityBounds,
        constraint = "finite Z boundaries and a valid continuation region at every interim analysis",
        relatedParameter = "criticalValues", relatedValue = design$criticalValues,
        context = list(
            zValues = directed, futilityBoundsScale = scale, minimumGap = minimumGap,
            violations = data.frame(
                stage = stage, scenario = scenario, input = input,
                futilityZ = z, efficacyZ = efficacy, directionUpper = upper
            )
        ),
        diagnosticId = if (.isTrialDesignPlanMeans(designPlan)) {
            "futility.means_continuation_region"
        } else {
            "futility.plan_continuation_region"
        }
    )
}

.resolvePlanFutility <- function(designPlan, functionName) {
    design <- designPlan$.design
    if (inherits(designPlan, "SimulationResultsMeans") && !isTRUE(designPlan$normalApproximation)) {
        .assertMeansTSimulationFutilitySupported(designPlan, functionName)
    }
    directed <- .getDirectedPlanFutilityBounds(designPlan)
    .assertPlanFutilityContinuationRegion(designPlan, directed, functionName)
    if (ncol(directed) == 1L) {
        .setPowerFutilityScenario(design, directed[, 1L])
    }
    designPlan$futilityBoundsZValueScale <- directed
    designPlan$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
}

# Applied Z boundaries use NA for a disabled comparison. Rows are interim
# stages, so the stage mask also applies to every column of a scenario matrix.
.getActiveFutilityZBounds <- function(zBounds, futilityStops) {
    disabled <- !is.na(futilityStops) & !futilityStops
    zBounds[disabled | zBounds <= C_FUTILITY_BOUNDS_MIN_VALUE] <- NA_real_
    return(zBounds)
}

.getDirectedPlanFutilityBounds <- function(designPlan) {
    design <- designPlan$.design
    stages <- seq_len(design$kMax - 1L)
    converted <- getFutilityBounds(
        sourceValue = design$futilityBounds,
        sourceScale = design$futilityBoundsScale,
        targetScale = "zValue",
        design = designPlan,
        stage = stages
    )
    directed <- matrix(as.numeric(converted), nrow = length(stages))
    if (!anyNA(design$futilityStops)) {
        directed[!design$futilityStops, ] <- C_FUTILITY_BOUNDS_DEFAULT
    }
    return(directed)
}

.setPowerFutilityScenario <- function(design, directed) {
    stored <- .applyDirectionOfAlternative(directed, design$directionUpper, type = "negateIfLower", phase = "design")
    .assertAreValidFutilityBounds(stored, kMax = design$kMax, directionUpper = design$directionUpper)
    design$futilityBoundsZValue <- stored
    design$.setParameterType("futilityBoundsZValue", C_PARAM_NOT_APPLICABLE)
}

.hasPlannedFutilityBounds <- function(designPlan) {
    return(!is.null(designPlan$futilityBoundsZValueScale) &&
        designPlan$isGeneratedParameter("futilityBoundsZValueScale"))
}

.hasPathSpecificFutilityBounds <- function(designPlan) {
    return(inherits(designPlan, c(
        "SimulationResultsMeans",
        "SimulationResultsMultiArmMeans",
        "SimulationResultsMultiArmRates",
        "SimulationResultsRates",
        "SimulationResultsSurvival",
        "SimulationResultsMultiArmSurvival",
        "SimulationResultsEnrichmentMeans",
        "SimulationResultsEnrichmentRates",
        "SimulationResultsEnrichmentSurvival"
    )) &&
        "futilityBoundZValue" %in% names(designPlan$.data))
}

.hasValidPlanFutilityBounds <- function(designPlan) {
    if (.hasPathSpecificFutilityBounds(designPlan)) {
        return(any(!is.na(designPlan$.data$futilityBoundZValue)))
    }
    if (.hasPlannedFutilityBounds(designPlan)) {
        return(any(designPlan$futilityBoundsZValueScale > C_FUTILITY_BOUNDS_MIN_VALUE))
    }
    return(.isTrialDesignWithValidFutilityBounds(designPlan$.design))
}

.hideFutilityStopsIfNotApplicable <- function(designPlan) {
    if (!.hasValidPlanFutilityBounds(designPlan)) {
        designPlan$.setParameterType("futilityStop", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("futilityPerStage", C_PARAM_NOT_APPLICABLE)
    }
}

.getSingleEventsPerStage <- function(cumulativeEventsPerStage) {
    singleEventsPerStage <- matrix(nrow = nrow(cumulativeEventsPerStage), ncol = ncol(cumulativeEventsPerStage))
    if (nrow(cumulativeEventsPerStage) > 1) {
        for (i in nrow(cumulativeEventsPerStage):2) {
            singleEventsPerStage[i, ] <- cumulativeEventsPerStage[i, ] - cumulativeEventsPerStage[i - 1, ]
        }
    }
    if (nrow(cumulativeEventsPerStage) > 0) {
        singleEventsPerStage[1, ] <- cumulativeEventsPerStage[1, ]
    }
    return(singleEventsPerStage)
}

.calculateSampleSizeMeansAndRates <- function(designPlan, exactSequential = NULL) {
    if (identical(designPlan$allocationRatioPlanned, 0)) {
        designPlan$optimumAllocationRatio <- TRUE
        designPlan$.setParameterType("optimumAllocationRatio", C_PARAM_USER_DEFINED)
    }

    if (.isTrialDesignPlanMeans(designPlan)) {
        sampleSizeFixed <- .getSampleSizeFixedMeans(
            useNullRatioContrast = designPlan$meanRatio && !designPlan$normalApproximation &&
                (.isPlanDependentFutilityDesign(designPlan$.design) || identical(designPlan$varianceMethod, "welch")),
            useWelch = .usesWelchDegreesOfFreedom(designPlan),
            alpha = designPlan$getAlpha(),
            beta = designPlan$getBeta(),
            sided = designPlan$getSided(),
            twoSidedPower = designPlan$getTwoSidedPower(),
            normalApproximation = designPlan$normalApproximation,
            meanRatio = designPlan$meanRatio,
            thetaH0 = designPlan$thetaH0,
            alternative = designPlan$alternative,
            stDev = designPlan$stDev,
            directionUpper = designPlan$directionUpper,
            groups = designPlan$groups,
            allocationRatioPlanned = designPlan$allocationRatioPlanned
        )
    } else {
        sampleSizeFixed <- .getSampleSizeFixedRates(
            alpha = designPlan$getAlpha(),
            beta = designPlan$getBeta(),
            sided = designPlan$getSided(),
            normalApproximation = designPlan$normalApproximation,
            conservative = designPlan$conservative,
            riskRatio = designPlan$riskRatio,
            thetaH0 = designPlan$thetaH0,
            pi1 = designPlan$pi1,
            pi2 = designPlan$pi2,
            directionUpper = designPlan$directionUpper,
            groups = designPlan$groups,
            allocationRatioPlanned = designPlan$allocationRatioPlanned
        )
    }

    # Fixed
    designPlan$nFixed <- sampleSizeFixed$nFixed
    designPlan$.setParameterType("nFixed", C_PARAM_GENERATED)
    if (designPlan$groups == 2) {
        designPlan$nFixed1 <- sampleSizeFixed$n1Fixed
        designPlan$nFixed2 <- sampleSizeFixed$n2Fixed
        designPlan$.setParameterType("nFixed1", C_PARAM_GENERATED)
        designPlan$.setParameterType("nFixed2", C_PARAM_GENERATED)
        designPlan$numberOfSubjects1 <- matrix(designPlan$nFixed1, nrow = 1)
        designPlan$numberOfSubjects2 <- matrix(designPlan$nFixed2, nrow = 1)
    }
    designPlan$numberOfSubjects <- matrix(designPlan$nFixed, nrow = 1)

    if (
        !is.null(sampleSizeFixed$allocationRatioPlanned) &&
            (length(designPlan$allocationRatioPlanned) != length(sampleSizeFixed$allocationRatioPlanned) ||
                sum(designPlan$allocationRatioPlanned == sampleSizeFixed$allocationRatioPlanned) !=
                    length(designPlan$allocationRatioPlanned))
        ) {
        designPlan$allocationRatioPlanned <- sampleSizeFixed$allocationRatioPlanned
        designPlan$.setParameterType("allocationRatioPlanned", C_PARAM_GENERATED)
    }

    # Sequential
    if (designPlan$.design$kMax > 1) {
        if (!is.null(exactSequential)) {
            sampleSizeSequential <- exactSequential
        } else if (.isPlanDependentFutilityDesign(designPlan$.design)) {
            sampleSizeSequential <- .getSampleSizeWithPlannedFutility(designPlan, sampleSizeFixed)
        } else if (.isTrialDesignPlanMeans(designPlan)) {
            sampleSizeSequential <- .getSampleSizeSequentialMeans(
                sampleSizeFixed,
                getDesignCharacteristics(designPlan$.design)
            )
        } else {
            sampleSizeSequential <- .getSampleSizeSequentialRates(
                sampleSizeFixed,
                getDesignCharacteristics(designPlan$.design)
            )
        }

        designPlan$informationRates <- sampleSizeSequential$informationRates
        if (
            ncol(designPlan$informationRates) == 1 &&
                identical(designPlan$informationRates[, 1], designPlan$.design$informationRates)
            ) {
            designPlan$.setParameterType("informationRates", C_PARAM_NOT_APPLICABLE)
        } else {
            designPlan$.setParameterType("informationRates", C_PARAM_GENERATED)
        }

        designPlan$maxNumberOfSubjects <- sampleSizeSequential$maxNumberOfSubjects
        designPlan$.setParameterType("maxNumberOfSubjects", C_PARAM_GENERATED)
        if (designPlan$groups == 2) {
            designPlan$maxNumberOfSubjects1 <- .getNumberOfSubjects1(
                designPlan$maxNumberOfSubjects,
                designPlan$allocationRatioPlanned
            )
            designPlan$maxNumberOfSubjects2 <- .getNumberOfSubjects2(
                designPlan$maxNumberOfSubjects,
                designPlan$allocationRatioPlanned
            )
            designPlan$.setParameterType("maxNumberOfSubjects1", C_PARAM_GENERATED)
            designPlan$.setParameterType("maxNumberOfSubjects2", C_PARAM_GENERATED)
        }

        designPlan$numberOfSubjects <- sampleSizeSequential$numberOfSubjects
        designPlan$.setParameterType("numberOfSubjects", C_PARAM_GENERATED)

        if (designPlan$groups == 2) {
            designPlan$numberOfSubjects1 <- sampleSizeSequential$numberOfSubjects1
            designPlan$numberOfSubjects2 <- sampleSizeSequential$numberOfSubjects2
            designPlan$.setParameterType("numberOfSubjects1", C_PARAM_GENERATED)
            designPlan$.setParameterType("numberOfSubjects2", C_PARAM_GENERATED)
        }

        designPlan$expectedNumberOfSubjectsH0 <- sampleSizeSequential$expectedNumberOfSubjectsH0
        designPlan$expectedNumberOfSubjectsH01 <- sampleSizeSequential$expectedNumberOfSubjectsH01
        designPlan$expectedNumberOfSubjectsH1 <- sampleSizeSequential$expectedNumberOfSubjectsH1
        designPlan$.setParameterType("expectedNumberOfSubjectsH0", C_PARAM_GENERATED)
        designPlan$.setParameterType("expectedNumberOfSubjectsH01", C_PARAM_GENERATED)
        designPlan$.setParameterType("expectedNumberOfSubjectsH1", C_PARAM_GENERATED)

        designPlan$.setParameterType("eventsFixed", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed1", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed2", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed", C_PARAM_NOT_APPLICABLE)

        if (all(designPlan$allocationRatioPlanned == 1)) {
            designPlan$.setParameterType("numberOfSubjects1", C_PARAM_NOT_APPLICABLE)
            designPlan$.setParameterType("numberOfSubjects2", C_PARAM_NOT_APPLICABLE)
        }

        if (!is.null(sampleSizeSequential$rejectPerStage)) {
            designPlan$rejectPerStage <- matrix(sampleSizeSequential$rejectPerStage, nrow = designPlan$.design$kMax)
            designPlan$.setParameterType("rejectPerStage", C_PARAM_GENERATED)

            designPlan$earlyStop <- unname(colSums(designPlan$rejectPerStage[-designPlan$.design$kMax, , drop = FALSE]))
            designPlan$.setParameterType("earlyStop", C_PARAM_GENERATED)
        }
        hasFutility <- if (.hasPlannedFutilityBounds(designPlan)) {
            .hasValidPlanFutilityBounds(designPlan)
        } else {
            !is.null(sampleSizeSequential$futilityPerStage) &&
                any(.getFutilityBounds(designPlan$.design) != C_FUTILITY_BOUNDS_DEFAULT, na.rm = TRUE)
        }
        if (hasFutility) {
            designPlan$futilityPerStage <- matrix(
                sampleSizeSequential$futilityPerStage,
                nrow = designPlan$.design$kMax - 1
            )
            designPlan$.setParameterType("futilityPerStage", C_PARAM_GENERATED)

            designPlan$futilityStop <- unname(colSums(designPlan$futilityPerStage))
            designPlan$.setParameterType("futilityStop", C_PARAM_GENERATED)

            designPlan$earlyStop <- designPlan$earlyStop + designPlan$futilityStop
            designPlan$.setParameterType("earlyStop", C_PARAM_GENERATED)
        }
    }

    .setDirectionUpperDesignPlan(designPlan)
    .addEffectScaleBoundaryDataToDesignPlan(designPlan)

    return(designPlan)
}

.getColumnCumSum <- function(x) {
    if (is.matrix(x)) {
        result <- x
        for (i in 1:ncol(x)) {
            result[, i] <- cumsum(x[, i])
        }
        return(result)
    }

    return(cumsum(x))
}

.getFarringtonManningValuesDiff <- function(..., rate1, rate2, theta, allocation) {
    if (theta == 0) {
        ml1 <- (allocation * rate1 + rate2) / (1 + allocation)
        ml2 <- ml1
        return(c(ml1, ml2))
    }

    a <- 1 + 1 / allocation
    b <- -(1 + 1 / allocation + rate1 + rate2 / allocation + theta * (1 / allocation + 2))
    c <- theta^2 + theta * (2 * rate1 + 1 / allocation + 1) + rate1 + rate2 / allocation
    d <- -theta * (1 + theta) * rate1

    v <- b^3 / (3 * a)^3 - b * c / (6 * a^2) + d / (2 * a)
    if (!is.na(v) && (v == 0)) {
        u <- sqrt(b^2 / (3 * a)^2 - c / (3 * a))
        w <- acos(-1) / 2
    } else {
        u <- sign(v) * sqrt(b^2 / (3 * a)^2 - c / (3 * a))
        w <- 1 / 3 * (acos(-1) + acos(v / u^3))
    }
    ml1 <- min(max(0, 2 * u * cos(w) - b / (3 * a)), 1)
    ml2 <- min(max(0, ml1 - theta), 1)

    return(c(ml1, ml2))
}

.getFarringtonManningValuesRatio <- function(..., rate1, rate2, theta, allocation) {
    if (theta == 1) {
        ml1 <- (allocation * rate1 + rate2) / (1 + allocation)
        ml2 <- ml1
        return(c(ml1, ml2))
    }

    a <- 1 + 1 / allocation
    b <- -((1 + rate2 / allocation) * theta + 1 / allocation + rate1)
    c <- (rate1 + rate2 / allocation) * theta
    ml1 <- (-b - sqrt(b^2 - 4 * a * c)) / (2 * a)
    ml2 <- ml1 / theta

    return(c(ml1, ml2))
}

#'
#' @title
#' Get Farrington Manning Values
#'
#' @description
#' Calculates and returns the maximum likelihood estimates under H0.
#'
#' @details
#' Calculation of maximum likelihood estimates under
#' H0: pi1 - pi2 = theta or H0: pi1 / pi2 = theta
#'
#' @references
#' Farrington & Manning (1990)
#' Wassmer (2003)
#'
#' @keywords internal
#'
#' @noRd
#'
.getFarringtonManningValues <- function(rate1, rate2, theta, allocation, method = c("diff", "ratio")) {
    method <- match.arg(method)
    if (method == "diff") {
        ml <- .getFarringtonManningValuesDiff(rate1 = rate1, rate2 = rate2, theta = theta, allocation = allocation)
    } else {
        ml <- .getFarringtonManningValuesRatio(rate1 = rate1, rate2 = rate2, theta = theta, allocation = allocation)
    }
    return(list(theta = theta, method = method, ml1 = ml[1], ml2 = ml[2]))
}

.getPiecewiseExpStartTimesWithoutLeadingZero <- function(piecewiseSurvivalTime) {
    if (is.null(piecewiseSurvivalTime) || length(piecewiseSurvivalTime) == 0 || all(is.na(piecewiseSurvivalTime))) {
        return(NA_real_)
    }

    if (piecewiseSurvivalTime[1] != 0) {
        stopIllegalArgument("the first value of 'piecewiseSurvivalTime' (", .arrayToString(piecewiseSurvivalTime),
            ") must be 0",
            functionName = ".getPiecewiseExpStartTimesWithoutLeadingZero",
            parameter = "piecewiseSurvivalTime",
            value = piecewiseSurvivalTime
        )
    }

    if (length(piecewiseSurvivalTime) == 1) {
        return(numeric(0))
    }

    if (length(piecewiseSurvivalTime) < 2) {
        stopIllegalArgument(
            "length of 'piecewiseSurvivalTime' (", length(piecewiseSurvivalTime), ") must be > 1",
            functionName = ".getPiecewiseExpStartTimesWithoutLeadingZero",
            parameter = "piecewiseSurvivalTime",
            value = length(piecewiseSurvivalTime)
        )
    }

    return(piecewiseSurvivalTime[2:length(piecewiseSurvivalTime)])
}

.addNumberOfSubjectsToPowerResult <- function(designPlan, cumulativeSubjects = NULL) {
    design <- designPlan$.design

    if (is.null(cumulativeSubjects)) {
        designPlan$numberOfSubjects <- matrix(rep(NA_real_, design$kMax), ncol = 1)
        designPlan$numberOfSubjects[1, 1] <- design$informationRates[1] * designPlan$maxNumberOfSubjects
        if (design$kMax > 1) {
            designPlan$numberOfSubjects[2:design$kMax, 1] <- (design$informationRates[2:design$kMax] -
                design$informationRates[1:(design$kMax - 1)]) *
                designPlan$maxNumberOfSubjects
        }

        designPlan$numberOfSubjects <- .getColumnCumSum(designPlan$numberOfSubjects)
    } else {
        designPlan$numberOfSubjects <- matrix(cumulativeSubjects, ncol = 1L)
    }

    designPlan$numberOfSubjects1 <- .getNumberOfSubjects1(
        designPlan$numberOfSubjects,
        designPlan$allocationRatioPlanned
    )
    designPlan$numberOfSubjects2 <- .getNumberOfSubjects2(
        designPlan$numberOfSubjects,
        designPlan$allocationRatioPlanned
    )

    if (designPlan$.design$kMax == 1) {
        designPlan$nFixed <- as.numeric(designPlan$numberOfSubjects)
        designPlan$.setParameterType("nFixed", C_PARAM_GENERATED)
        if (designPlan$groups == 2) {
            designPlan$nFixed1 <- as.numeric(designPlan$numberOfSubjects1)
            designPlan$nFixed2 <- as.numeric(designPlan$numberOfSubjects2)
            designPlan$.setParameterType("nFixed1", C_PARAM_GENERATED)
            designPlan$.setParameterType("nFixed2", C_PARAM_GENERATED)
        }
    } else {
        designPlan$.setParameterType("numberOfSubjects", C_PARAM_GENERATED)

        if (designPlan$groups == 1 || all(designPlan$allocationRatioPlanned == 1)) {
            designPlan$.setParameterType("numberOfSubjects1", C_PARAM_NOT_APPLICABLE)
            designPlan$.setParameterType("numberOfSubjects2", C_PARAM_NOT_APPLICABLE)
        } else {
            designPlan$.setParameterType("numberOfSubjects1", C_PARAM_GENERATED)
            designPlan$.setParameterType("numberOfSubjects2", C_PARAM_GENERATED)
        }
    }
}

.catLegendEnrichment <- function(parameterSet, consoleOutputEnabled) {
    if (is.null(parameterSet) || is.null(parameterSet$effectList) ||
            is.null(parameterSet$effectList$subGroups)) {
        return(invisible())
    }

    subGroups <- parameterSet$effectList$subGroups
    if (any(grepl("^S\\d", subGroups))) {
        parameterSet$.cat(paste0("  S<i>: subpopulation i\n"), consoleOutputEnabled = consoleOutputEnabled)
    } else if (any(grepl("^S", subGroups))) {
        parameterSet$.cat(paste0("  S: subpopulation\n"), consoleOutputEnabled = consoleOutputEnabled)
    }
    parameterSet$.cat(paste0("  F: full population\n"), consoleOutputEnabled = consoleOutputEnabled)
    if (length(subGroups) > 1) {
        parameterSet$.cat(
            paste0("  R: remaining population\n"),
            consoleOutputEnabled = consoleOutputEnabled
        )
    }
}
