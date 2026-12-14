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

.getFixedMeansPowerResidual <- function(n2, ratio, stDev, effect, alpha, beta, controlWeight, useWelch) {
    n1 <- ratio * n2
    if (!useWelch) {
        df <- max(0.001, n2 * (1 + ratio) - 2)
    } else {
        df <- .getWelchDegreesOfFreedom(n1, n2, stDev, controlWeight)
    }
    critical <- stats::qt(1 - alpha, df)
    noncentrality <- sqrt(n2) * effect / sqrt(stDev[1L]^2 / ratio + (controlWeight * stDev[2L])^2)
    return(stats::pt(critical, df, noncentrality) - beta)
}

.getSampleSizeFixedMeans <- function(
        ...,
        alpha = 0.025,
        beta = 0.2,
        sided = 1,
        twoSidedPower = C_TWO_SIDED_POWER_DEFAULT,
        normalApproximation = FALSE,
        meanRatio = FALSE,
        thetaH0 = 0,
        alternative = C_ALTERNATIVE_DEFAULT,
        stDev = C_STDEV_DEFAULT,
        directionUpper = C_DIRECTION_UPPER_DEFAULT,
        groups = 2,
        allocationRatioPlanned = C_ALLOCATION_RATIO_DEFAULT,
        useNullRatioContrast = FALSE,
        useWelch = length(unique(stDev)) == 2L) {
    nFixed <- rep(NA_real_, length(alternative))

    if ((length(stDev) == 1) && (groups == 2)) {
        stDev <- rep(stDev, 2)
    }

    for (i in seq_len(length(alternative))) {
        theta <- alternative[i]
        effect <- theta - thetaH0
        effect <- .applyDirectionOfAlternative(effect, directionUpper,
            type = "negateIfLower", phase = "planning"
        )
        effectAbsolute <- abs(effect)

        if (groups == 1) {
            if (sided == 1 || !twoSidedPower) {
                if (!normalApproximation) {
                    up <- 2
                    while (stats::pt(
                        stats::qt(1 - alpha / sided, up - 1), max(0.001, up - 1),
                        sqrt(up) * effectAbsolute / stDev
                    ) > beta) {
                        up <- 2 * up
                    }
                    nFixed[i] <- .getOneDimensionalRoot(
                        function(n) {
                            return(stats::pt(
                                stats::qt(1 - alpha / sided, max(0.001, n - 1)),
                                max(0.001, n - 1), sqrt(n) * effectAbsolute / stDev
                            ) - beta)
                        },
                        lower = 0.001, upper = up, tolerance = 1e-04,
                        callingFunctionInformation = ".getSampleSizeFixedMeans"
                    )
                } else {
                    nFixed[i] <- (.getOneMinusQNorm(alpha / sided) +
                        .getOneMinusQNorm(beta))^2 / (effect / stDev)^2
                }
            } else {
                up <- 2
                while (stats::pt(
                    stats::qt(1 - alpha / 2, max(0.001, up - 1)), max(0.001, up - 1),
                    sqrt(up) * effect / stDev
                ) -
                    stats::pt(
                        -stats::qt(1 - alpha / 2, max(0.001, up - 1)),
                        max(0.001, up - 1), sqrt(up) * effect / stDev
                    ) > beta) {
                    up <- 2 * up
                }
                if (!normalApproximation) {
                    nFixed[i] <- .getOneDimensionalRoot(
                        function(n) {
                            return(stats::pt(
                                stats::qt(1 - alpha / 2, max(0.001, n - 1)), max(0.001, n - 1),
                                sqrt(n) * effect / stDev
                            ) - stats::pt(
                                -stats::qt(1 - alpha / 2, max(0.001, n - 1)),
                                max(0.001, n - 1), sqrt(n) * effect / stDev
                            ) - beta)
                        },
                        lower = 0.001, upper = up, tolerance = 1e-04,
                        callingFunctionInformation = ".getSampleSizeFixedMeans"
                    )
                } else {
                    nFixed[i] <- .getOneDimensionalRoot(
                        function(n) {
                            return(stats::pnorm(.getOneMinusQNorm(alpha / 2) -
                                sqrt(n) * effect / stDev) -
                                stats::pnorm(-.getOneMinusQNorm(alpha / 2) - sqrt(n) * effect / stDev) - beta)
                        },
                        lower = 0.001, upper = up, tolerance = 1e-04,
                        callingFunctionInformation = ".getSampleSizeFixedMeans"
                    )
                }
            }
        } else if (groups == 2) {
            if (sided == 1 || !twoSidedPower) {
                if (!meanRatio || useNullRatioContrast) {
                    # allocationRatioPlanned = 0 provides optimum sample size
                    if (allocationRatioPlanned == 0) {
                        allocationRatioPlanned <- stDev[1] / stDev[2]
                    }
                    if (!normalApproximation) {
                        controlWeight <- if (useNullRatioContrast) {
                            thetaH0
                        } else {
                            1
                        }
                        lower <- 0.001
                        if (useWelch) {
                            lower <- max(1, 1 / allocationRatioPlanned) * (1 + 16 * .Machine$double.eps)
                        }
                        up <- max(2, 2 * lower)
                        while (.getFixedMeansPowerResidual(
                            up, allocationRatioPlanned, stDev,
                            effectAbsolute, alpha / sided, beta, controlWeight, useWelch
                        ) > 0) {
                            up <- 2 * up
                        }
                        n2Fixed <- .getOneDimensionalRoot(
                            .getFixedMeansPowerResidual,
                            ratio = allocationRatioPlanned, stDev = stDev,
                            effect = effectAbsolute, alpha = alpha / sided, beta = beta,
                            controlWeight = controlWeight, useWelch = useWelch,
                            lower = lower, upper = up, tolerance = 1e-04,
                            callingFunctionInformation = ".getSampleSizeFixedMeans"
                        )
                        nFixed[i] <- n2Fixed * (1 + allocationRatioPlanned)
                    } else {
                        nFixed[i] <- (1 + allocationRatioPlanned) *
                            (stDev[1]^2 + allocationRatioPlanned * stDev[2]^2) / allocationRatioPlanned *
                            (.getOneMinusQNorm(alpha / sided) + .getOneMinusQNorm(beta))^2 /
                            effect^2
                    }
                } else {
                    theta <- ifelse(isFALSE(directionUpper), alternative, thetaH0)

                    # allocationRatioPlanned = 0 provides optimum sample size
                    if (allocationRatioPlanned == 0) {
                        allocationRatioPlanned <- 1 / theta * stDev[1] / stDev[2]
                    }
                    if (!normalApproximation) {
                        up <- 2
                        while (stats::pt(
                            stats::qt(
                                1 - alpha / sided,
                                up * (1 + allocationRatioPlanned) - 2
                            ),
                            up * (1 + allocationRatioPlanned) - 2,
                            sqrt(up) * effectAbsolute /
                                sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2 * theta^2)
                        ) > beta) {
                            up <- 2 * up
                        }
                        n2Fixed <- .getOneDimensionalRoot(
                            function(n2) {
                                if (!useWelch) {
                                    df <- max(0.001, n2 * (1 + allocationRatioPlanned) - 2)
                                } else {
                                    n1 <- allocationRatioPlanned * n2
                                    u <- stDev[1]^2 / n1 / (stDev[1]^2 / n1 + stDev[2]^2 / n2)
                                    df <- max(0.001, 1 / (u^2 / (n1 - 1) + (1 - u)^2 / (n2 - 1)))
                                }
                                return(stats::pt(
                                    stats::qt(1 - alpha / sided, df), df,
                                    sqrt(n2) * effectAbsolute /
                                        sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2 * theta^2)
                                ) - beta)
                            },
                            lower = 0.001, upper = up, tolerance = 1e-04,
                            callingFunctionInformation = ".getSampleSizeFixedMeans"
                        )
                        nFixed[i] <- n2Fixed * (1 + allocationRatioPlanned)
                    } else {
                        nFixed[i] <- (1 + allocationRatioPlanned) *
                            (stDev[1]^2 / allocationRatioPlanned + theta^2 * stDev[2]^2) *
                            (.getOneMinusQNorm(alpha / sided) + .getOneMinusQNorm(beta))^2 /
                            effect^2
                    }
                }
            } else {
                if (!normalApproximation) {
                    if (allocationRatioPlanned == 0) {
                        allocationRatioPlanned <- stDev[1] / stDev[2]
                    }
                    up <- 2
                    while (stats::pt(
                        stats::qt(
                            1 - alpha / 2,
                            up * (1 + allocationRatioPlanned) - 2
                        ),
                        up * (1 + allocationRatioPlanned) - 2,
                        sqrt(up) * effect /
                            sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)
                    ) - stats::pt(
                        -stats::qt(
                            1 - alpha / 2,
                            up * (1 + allocationRatioPlanned) - 2
                        ),
                        up * (1 + allocationRatioPlanned) - 2,
                        sqrt(up) * effect /
                            sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)
                    ) > beta) {
                        up <- 2 * up
                    }
                    n2Fixed <- .getOneDimensionalRoot(
                        function(n2) {
                            if (!useWelch) {
                                df <- max(0.001, n2 * (1 + allocationRatioPlanned) - 2)
                            } else {
                                n1 <- allocationRatioPlanned * n2
                                u <- stDev[1]^2 / n1 / (stDev[1]^2 / n1 + stDev[2]^2 / n2)
                                df <- max(0.001, 1 / (u^2 / (n1 - 1) + (1 - u)^2 / (n2 - 1)))
                            }
                            return(stats::pt(
                                stats::qt(1 - alpha / 2, df), df,
                                sqrt(n2) * effect /
                                    sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)
                            ) - stats::pt(
                                -stats::qt(
                                    1 - alpha / 2, df
                                ), df,
                                sqrt(n2) * effect /
                                    sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)
                            ) - beta)
                        },
                        lower = 0.001, upper = up, tolerance = 1e-04,
                        callingFunctionInformation = ".getSampleSizeFixedMeans"
                    )
                    nFixed[i] <- n2Fixed * (1 + allocationRatioPlanned)
                } else {
                    up <- 2
                    while (stats::pnorm(.getOneMinusQNorm(alpha / 2) -
                        sqrt(up) * effect /
                            sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)) -
                        stats::pnorm(-.getOneMinusQNorm(alpha / 2) -
                            sqrt(up) * effect /
                                sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2))
                    > beta) {
                        up <- 2 * up
                    }
                    n2Fixed <-
                        .getOneDimensionalRoot(
                            function(n2) {
                                return(stats::pnorm(.getOneMinusQNorm(alpha / 2) -
                                    sqrt(n2) * effect /
                                        sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2)) -
                                    stats::pnorm(-.getOneMinusQNorm(alpha / 2) -
                                        sqrt(n2) * effect /
                                            sqrt(stDev[1]^2 / allocationRatioPlanned + stDev[2]^2))
                                    - beta)
                            },
                            lower = 0.001, upper = up, tolerance = 1e-04,
                            callingFunctionInformation = ".getSampleSizeFixedMeans"
                        )
                    nFixed[i] <- n2Fixed * (1 + allocationRatioPlanned)
                }
            }
        }
    }

    if (groups == 1) {
        return(list(
            alpha = alpha,
            beta = beta,
            sided = sided,
            groups = groups,
            thetaH0 = thetaH0,
            alternative = alternative,
            stDev = stDev,
            directionUpper = directionUpper,
            normalApproximation = normalApproximation,
            nFixed = nFixed
        ))
    } else if (groups == 2) {
        n1Fixed <- nFixed * allocationRatioPlanned / (1 + allocationRatioPlanned)
        n2Fixed <- n1Fixed / allocationRatioPlanned
        return(list(
            alpha = alpha,
            beta = beta,
            sided = sided,
            groups = groups,
            allocationRatioPlanned = allocationRatioPlanned,
            thetaH0 = thetaH0,
            meanRatio = meanRatio,
            alternative = alternative,
            stDev = stDev,
            directionUpper = directionUpper,
            normalApproximation = normalApproximation,
            n1Fixed = n1Fixed,
            n2Fixed = n2Fixed,
            nFixed = nFixed
        ))
    }
}

.getSampleSizeSequentialMeans <- function(fixedSampleSize, designCharacteristics) {
    kMax <- designCharacteristics$.design$kMax
    numberOfSubjects <- matrix(NA_real_, kMax, length(fixedSampleSize$alternative))
    numberOfSubjects1 <- matrix(NA_real_, kMax, length(fixedSampleSize$alternative))
    numberOfSubjects2 <- matrix(NA_real_, kMax, length(fixedSampleSize$alternative))
    maxNumberOfSubjects <- rep(NA_real_, length(fixedSampleSize$alternative))
    expectedNumberOfSubjectsH0 <- rep(NA_real_, length(fixedSampleSize$alternative))
    expectedNumberOfSubjectsH01 <- rep(NA_real_, length(fixedSampleSize$alternative))
    expectedNumberOfSubjectsH1 <- rep(NA_real_, length(fixedSampleSize$alternative))

    informationRates <- designCharacteristics$information / designCharacteristics$shift

    for (i in seq_len(length(fixedSampleSize$alternative))) {
        maxNumberOfSubjects[i] <- fixedSampleSize$nFixed[i] * designCharacteristics$inflationFactor

        numberOfSubjects[, i] <- maxNumberOfSubjects[i] *
            c(informationRates[1], (informationRates[2:kMax] - informationRates[1:(kMax - 1)]))

        expectedNumberOfSubjectsH0[i] <- designCharacteristics$averageSampleNumber0 *
            fixedSampleSize$nFixed[i]
        expectedNumberOfSubjectsH01[i] <- designCharacteristics$averageSampleNumber01 *
            fixedSampleSize$nFixed[i]
        expectedNumberOfSubjectsH1[i] <- designCharacteristics$averageSampleNumber1 *
            fixedSampleSize$nFixed[i]

        if (fixedSampleSize$groups == 2) {
            if (length(fixedSampleSize$allocationRatioPlanned) > 1) {
                allocationRatioPlanned <- fixedSampleSize$allocationRatioPlanned[i]
            } else {
                allocationRatioPlanned <- fixedSampleSize$allocationRatioPlanned
            }
            numberOfSubjects1[, i] <- numberOfSubjects[, i] * allocationRatioPlanned /
                (1 + allocationRatioPlanned)
            numberOfSubjects2[, i] <- numberOfSubjects[, i] / (1 + allocationRatioPlanned)
        }
    }

    if (fixedSampleSize$groups == 1) {
        return(list(
            alpha = fixedSampleSize$alpha,
            beta = fixedSampleSize$beta,
            sided = fixedSampleSize$sided,
            groups = fixedSampleSize$groups,
            thetaH0 = fixedSampleSize$thetaH0,
            alternative = fixedSampleSize$alternative,
            stDev = fixedSampleSize$stDev,
            normalApproximation = fixedSampleSize$normalApproximation,
            informationRates = matrix(informationRates, ncol = 1),
            maxNumberOfSubjects = maxNumberOfSubjects,
            numberOfSubjects = .getColumnCumSum(numberOfSubjects),
            expectedNumberOfSubjectsH0 = expectedNumberOfSubjectsH0,
            expectedNumberOfSubjectsH01 = expectedNumberOfSubjectsH01,
            expectedNumberOfSubjectsH1 = expectedNumberOfSubjectsH1,
            rejectPerStage = designCharacteristics$rejectionProbabilities,
            futilityPerStage = designCharacteristics$futilityProbabilities
        ))
    } else {
        return(list(
            alpha = fixedSampleSize$alpha,
            beta = fixedSampleSize$beta,
            sided = fixedSampleSize$sided,
            groups = fixedSampleSize$groups,
            allocationRatioPlanned = fixedSampleSize$allocationRatioPlanned,
            thetaH0 = fixedSampleSize$thetaH0,
            alternative = fixedSampleSize$alternative,
            stDev = fixedSampleSize$stDev,
            normalApproximation = fixedSampleSize$normalApproximation,
            meanRatio = fixedSampleSize$meanRatio,
            informationRates = matrix(informationRates, ncol = 1),
            maxNumberOfSubjects = maxNumberOfSubjects,
            numberOfSubjects = .getColumnCumSum(numberOfSubjects),
            numberOfSubjects1 = .getColumnCumSum(numberOfSubjects1),
            numberOfSubjects2 = .getColumnCumSum(numberOfSubjects2),
            expectedNumberOfSubjectsH0 = expectedNumberOfSubjectsH0,
            expectedNumberOfSubjectsH01 = expectedNumberOfSubjectsH01,
            expectedNumberOfSubjectsH1 = expectedNumberOfSubjectsH1,
            rejectPerStage = designCharacteristics$rejectionProbabilities,
            futilityPerStage = designCharacteristics$futilityProbabilities
        ))
    }
}

# 'maxNumberOfSubjects' is only applicable for 'objectType' = "power"
.createDesignPlanMeans <- function(
        ...,
        objectType = c("sampleSize", "power"),
        design,
        normalApproximation = FALSE,
        meanRatio = FALSE,
        thetaH0 = ifelse(meanRatio, 1, 0),
        alternative = NA_real_,
        stDev = C_STDEV_DEFAULT,
        directionUpper = NA,
        maxNumberOfSubjects = NA_real_,
        groups = 2,
        allocationRatioPlanned = NA_real_,
        varianceMethod = "auto") {
    objectType <- match.arg(objectType)

    .assertIsTrialDesignInverseNormalOrGroupSequentialOrFixed(design)
    .assertIsValidAlphaAndBeta(design$alpha, design$beta)
    .assertIsValidSidedParameter(design$sided)
    .assertIsValidGroupsParameter(groups)
    stDev <- .assertIsValidStandardDeviation(stDev, groups = groups)
    .assertIsSingleNumber(thetaH0, "thetaH0")
    .assertIsNumericVector(alternative, "alternative")
    .assertIsSingleLogical(meanRatio, "meanRatio")
    .assertIsValidThetaH0(thetaH0, endpoint = "means", groups = groups, ratioEnabled = meanRatio)
    .assertIsSingleLogical(normalApproximation, "normalApproximation")

    if (meanRatio) {
        if (identical(alternative, C_ALTERNATIVE_POWER_SIMULATION_DEFAULT)) {
            alternative <- C_ALTERNATIVE_POWER_SIMULATION_MEAN_RATIO_DEFAULT
        }
        .assertIsInOpenInterval(alternative, "alternative",
            lower = 0, upper = NULL, naAllowed = TRUE
        )
    }

    designPlan <- TrialDesignPlanMeans$new(
        design = design,
        meanRatio = meanRatio,
        objectType = objectType
    )

    if (objectType == "sampleSize") {
        directionUpper <- .assertIsValidDirectionUpper(
            directionUpper, design,
            objectType = objectType,
            userFunctionCallEnabled = TRUE, default = NA
        )

        if (!anyNA(alternative)) {
            if (any(alternative - thetaH0 == 0)) {
                stopIllegalArgument("any 'alternative' (", .arrayToString(alternative), ") ",
                    "must be != 'thetaH0' (", thetaH0, ")",
                    functionName = ".createDesignPlanMeans",
                    parameter = "alternative",
                    value = alternative,
                    relatedParameter = "thetaH0",
                    relatedValue = thetaH0,
                    diagnosticId = "planning.alternative_equals_null"
                )
            }
        }
    } else {
        directionUpper <- .setDirectionUpper(
            designPlan,
            design,
            directionUpper,
            objectType = objectType,
            endpoint = "means",
            userFunctionCallEnabled = !identical(objectType, "sampleSize")
        )
    }


    designPlan$criticalValuesPValueScale <- matrix(design$stageLevels, ncol = 1)
    if (design$sided == 2) {
        designPlan$criticalValuesPValueScale <- designPlan$criticalValuesPValueScale * 2
    }
    designPlan$.setParameterType("criticalValuesPValueScale", C_PARAM_NOT_APPLICABLE)

    if (!.isPlanDependentFutilityDesign(design) && .hasApplicableFutilityBounds(design)) {
        designPlan$futilityBoundsPValueScale <- matrix(1 - stats::pnorm(.getFutilityBounds(design)), ncol = 1)
        designPlan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)
    }

    if (groups == 2) {
        if (design$sided == 2 && ((thetaH0 != 0 && !meanRatio) ||
                (thetaH0 != 1 && meanRatio))) {
            stopIllegalArgument("two-sided case is implemented only for superiority testing ",
                "(i.e., thetaH0 = ", ifelse(meanRatio, 1, 0), ")",
                functionName = ".createDesignPlanMeans",
                diagnosticId = "planning.two_sided_requires_superiority"
            )
        }

        if (is.na(allocationRatioPlanned)) {
            allocationRatioPlanned <- C_ALLOCATION_RATIO_DEFAULT
        }

        if (allocationRatioPlanned < 0) {
            stopIllegalArgument("'allocationRatioPlanned' (", allocationRatioPlanned, ") must be >= 0",
                functionName = ".createDesignPlanMeans",
                parameter = "allocationRatioPlanned", value = allocationRatioPlanned
            )
        }

        .setValueAndParameterType(
            designPlan, "allocationRatioPlanned",
            allocationRatioPlanned, C_ALLOCATION_RATIO_DEFAULT
        )

        if (meanRatio && thetaH0 <= 0) {
            stopIllegalArgument("null hypothesis mean ratio is not allowed be negative or zero, ",
                "i.e., 'thetaH0' must be > 0 if 'meanRatio' = TRUE",
                functionName = ".createDesignPlanMeans",
                parameter = "thetaH0",
                relatedParameter = "meanRatio",
                value = thetaH0
            )
        }
    }

    .setValueAndParameterType(
        designPlan, "normalApproximation",
        normalApproximation, FALSE
    )
    .setValueAndParameterType(designPlan, "meanRatio", meanRatio, FALSE)
    .setValueAndParameterType(designPlan, "thetaH0", thetaH0, 0)
    if (objectType == "power") {
        .setValueAndParameterType(
            designPlan, "alternative", alternative,
            C_ALTERNATIVE_POWER_SIMULATION_DEFAULT
        )
    } else {
        .setValueAndParameterType(
            designPlan, "alternative",
            alternative, C_ALTERNATIVE_DEFAULT
        )
    }
    .setValueAndParameterType(designPlan, "stDev", stDev, C_STDEV_DEFAULT)
    .setValueAndParameterType(
        designPlan, "directionUpper",
        directionUpper, C_DIRECTION_UPPER_DEFAULT
    )
    if (objectType == "power") {
        .assertIsValidMaxNumberOfSubjects(maxNumberOfSubjects)
        .setValueAndParameterType(
            designPlan, "maxNumberOfSubjects",
            maxNumberOfSubjects, NA_real_
        )
        designPlan$.setParameterType("effect", C_PARAM_DERIVED)
    }
    .setValueAndParameterType(designPlan, "groups", groups, 2)
    if (groups == 1) {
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
        designPlan$.setParameterType("meanRatio", C_PARAM_NOT_APPLICABLE)

        if (length(allocationRatioPlanned) == 1 && !is.na(allocationRatioPlanned)) {
            warnArgumentIgnored("'allocationRatioPlanned' (", allocationRatioPlanned,
                ") will be ignored because it is not applicable for 'groups' = 1",
                parameter = "allocationRatioPlanned",
                value = allocationRatioPlanned,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "groups must be 2",
                diagnosticId = "planning.two_group_argument_ignored"
            )
        }
        designPlan$.setParameterType("allocationRatioPlanned", C_PARAM_NOT_APPLICABLE)
    }

    functionName <- if (objectType == "power") {
        "getPowerMeans"
    } else {
        "getSampleSizeMeans"
    }
    .setMeansVarianceMethod(designPlan, varianceMethod, functionName)
    return(designPlan)
}

#'
#' @title
#' Get Sample Size Means
#'
#' @description
#' Returns the sample size for testing means in one or two samples.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_groups
#' @inheritParams param_varianceMethod
#' @param normalApproximation The type of computation of the p-values. If \code{TRUE}, the variance is
#'        assumed to be known, default is \code{FALSE}, i.e., the calculations are performed
#'        with the t distribution.
#' @param meanRatio If \code{TRUE}, the sample size for
#'        one-sided testing of H0: \code{mu1 / mu2 = thetaH0} is calculated, default is \code{FALSE}.
#' @inheritParams param_thetaH0
#' @inheritParams param_alternative
#' @inheritParams param_stDev
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned_sampleSize
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the stage-wise and maximum sample size for testing means.
#' In a two treatment groups design, additionally, an allocation ratio = \code{n1 / n2}
#' can be specified where \code{n1} and \code{n2} are the number of subjects in the two treatment groups.
#' A null hypothesis value thetaH0 != 0 for testing the difference of two means or
#' thetaH0 != 1 for testing the ratio of two means can be specified.
#' Critical bounds and stopping for futility bounds are provided at the effect scale
#' (mean, mean difference, or mean ratio, respectively) for each sample size calculation separately.
#'
#' With normal approximation, one-sided designs with manual, non-binding futility
#' can specify limits on the treatment-effect or null-centered effect-estimate scale.
#' For each alternative, the calculation finds the continuous maximum sample size
#' attaining the design power (minimum 1). With two to ten analyses, if an active limit
#' exceeds the planning effect in the rejection direction, the plan reports the smallest
#' admissible total sample size and all target-power intervals for each alternative in
#' \code{targetPowerIntervals}. Endpoints are continuous. Power within \code{1e-10}
#' of the target at an extremum is treated as a contact. Rounding a sample size
#' can take it outside the interval. With more than ten analyses the active limits
#' must not exceed the planning effect in the rejection direction. Two groups require a fixed
#' positive allocation ratio. Each column of \code{futilityBoundsZValueScale}
#' corresponds to one alternative, in input order. Expected sample sizes under
#' the null, intermediate and alternative effects use the same stopping rule.
#'
#' With unknown variance, one-sample means, two-sample mean differences and mean ratios
#' with fixed positive allocation support null futility boundaries at all active
#' interim analyses: \code{thetaH0} on \code{treatmentEffect}, or zero on
#' \code{effectEstimate}. The continuous sample size is determined separately for
#' each alternative using the t-adjusted drift from \code{getPowerMeans()}.
#' For inverse normal designs, the selected \code{treatmentEffectConversion} is applied
#' at each candidate sample size. Stagewise conversion requires valid degrees of freedom
#' in every contributing stage.
#' The first active analysis must have positive residual degrees of freedom and,
#' with two groups, at least one planned subject per group. Unequal planned standard
#' deviations use Welch degrees of freedom and require strictly more than one
#' planned subject in each group at the first active analysis. If the target is
#' already attained there, the plan returns a numerically admissible sample size
#' just inside the open lower limit for Welch plans, or the admissible limit otherwise.
#' With two to ten analyses and no delayed information, one-sample means, two-sample
#' mean differences and mean ratios support signed directed futility effects. For
#' nonpositive limits with an active negative limit, an infinite upper endpoint
#' denotes attainment for all larger sample sizes. For each alternative the plan
#' returns the smallest admissible sample size and all continuous target-power intervals. Crossing brackets are resolved to a relative
#' sample size width of at most \code{1e-7}. A numerical resolution error is reported
#' when the search cannot separate crossings (for example near a tangency).
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family sample size functions
#'
#' @template examples_get_sample_size_means
#'
#' @export
#'
getSampleSizeMeans <- function(
        design = NULL,
        ...,
        groups = 2L,
        normalApproximation = FALSE,
        meanRatio = FALSE,
        thetaH0 = ifelse(meanRatio, 1, 0),
        alternative = seq(0.2, 1, 0.2),
        stDev = 1,
        directionUpper = NA,
        allocationRatioPlanned = NA_real_,
        varianceMethod = "auto") {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "sampleSize", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSampleSizeMeans",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = FALSE
            ), ...
        )
    } else {
        .assertIsTrialDesign(design)
        .warnInCaseOfUnknownArguments(functionName = "getSampleSizeMeans", ...)
        .warnInCaseOfTwoSidedPowerArgument(...)
        design <- .resetPipeOperatorQueue(design)
    }

    if (!is.null(design$futilityBoundsScale) && design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES) {
        design <- design$clone(deep = TRUE)
        design$futilityBoundsZValue <- rep(NA_real_, design$kMax - 1L)
        design$.setParameterType("futilityBoundsZValue", C_PARAM_PLAN_DEPENDENT)
    }
    designPlan <- .createDesignPlanMeans(
        objectType = "sampleSize",
        varianceMethod = varianceMethod,
        design = design,
        normalApproximation = normalApproximation,
        meanRatio = meanRatio,
        thetaH0 = thetaH0,
        alternative = alternative,
        stDev = stDev,
        directionUpper = directionUpper,
        groups = groups,
        allocationRatioPlanned = allocationRatioPlanned,
        ...
    )

    if (.isPlanDependentFutilityDesign(design)) {
        .setDirectionUpperDesignPlan(designPlan)
        .assertSampleSizeFutilitySupported(designPlan, "getSampleSizeMeans")
    }
    return(.calculateSampleSizeMeansAndRates(designPlan))
}

#'
#' @title
#' Get Power Means
#'
#' @description
#' Returns the power, stopping probabilities, and expected sample size for
#' testing means in one or two samples at given maximum sample size.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_groups
#' @inheritParams param_varianceMethod
#' @param normalApproximation The type of computation of the p-values. If \code{TRUE}, the variance is
#'        assumed to be known, default is \code{FALSE}, i.e., the calculations are performed
#'        with the t distribution.
#' @param meanRatio If \code{TRUE}, the power for
#'        one-sided testing of H0: \code{mu1 / mu2 = thetaH0} is calculated, default is \code{FALSE}.
#' @inheritParams param_thetaH0
#' @inheritParams param_alternative
#' @inheritParams param_stDev
#' @inheritParams param_directionUpper
#' @inheritParams param_maxNumberOfSubjects
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the power, stopping probabilities,
#' and expected sample size for testing means at given sample size.
#' In a two treatment groups design, additionally, an allocation ratio = \code{n1 / n2}
#' can be specified where \code{n1} and \code{n2} are the number
#' of subjects in the two treatment groups.
#' A null hypothesis value thetaH0 != 0 for testing the difference of two means
#' or \code{thetaH0 != 1} for testing the ratio of two means can be specified.
#' For the specified sample size, critical bounds and stopping for futility
#' bounds are provided at the effect scale (mean, mean difference, or
#' mean ratio, respectively)
#'
#' With one-sided, non-binding futility, a design can supply interim boundaries
#' on the \code{treatmentEffect} or \code{effectEstimate} scale. With unknown
#' variance this supports one-sample means and two-sample mean differences or
#' mean ratios with a fixed positive allocation ratio. For mean ratios, planned
#' standard deviations are relative to the control mean. Unequal planned standard
#' deviations use Welch-Satterthwaite degrees of freedom by default. For mean ratios, the
#' control variance contribution is weighted by the squared null ratio for both
#' the final power drift and the t transformation of the boundaries.
#' At each look, \code{treatmentEffect} uses the directed effect standardized
#' by planned Fisher information and, with unknown variance, its Student t to Z
#' transformation. Inverse normal designs use the cumulative sample size by default.
#' With \code{treatmentEffectConversion = "stagewise"}, each contributing stage uses
#' its own sample size and degrees of freedom before inverse normal combination.
#' The null-centered \code{effectEstimate} uses the Wald
#' transformation for either variance assumption. All alternatives share the
#' boundaries at the specified sample size. The design can be reused.
#' With explicit \code{"pooled"} and unequal planned standard deviations, one-sided fixed and two- to ten-stage
#' inverse normal plans integrate the distribution of the pooled t statistic at fixed cohort sizes.
#' Treatment-effect bounds use the expected pooled variance. Effect-estimate bounds use the group-specific
#' contrast variance. Under the null, the rejection probability can differ from the nominal alpha.
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family power functions
#'
#' @template examples_get_power_means
#'
#' @export
#'
getPowerMeans <- function(
        design = NULL,
        ...,
        groups = 2L,
        normalApproximation = FALSE,
        meanRatio = FALSE,
        thetaH0 = ifelse(meanRatio, 1, 0),
        alternative = seq(0, 1, 0.2),
        stDev = 1,
        directionUpper = NA,
        maxNumberOfSubjects = NA_real_,
        allocationRatioPlanned = NA_real_,
        varianceMethod = "auto") {
    .assertIsValidMaxNumberOfSubjects(maxNumberOfSubjects)

    if ((length(stDev) == 1) && (groups == 2)) {
        stDev <- rep(stDev, 2)
    }

    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "power", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getPowerMeans",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = TRUE
            ), ...
        )
    } else {
        .warnInCaseOfUnknownArguments(functionName = "getPowerMeans", ...)
        .assertIsTrialDesign(design)
        .warnInCaseOfTwoSidedPowerArgument(...)
        .warnInCaseOfTwoSidedPowerIsDisabled(design)
        design <- .resetPipeOperatorQueue(design)
    }

    # Isolate all plan-specific calculations from the reusable source design.
    resolveFutilityBounds <- !is.null(design$futilityBoundsScale) &&
        design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES
    if (resolveFutilityBounds) {
        design <- design$clone(deep = TRUE)
    }

    designPlan <- .createDesignPlanMeans(
        objectType = "power",
        varianceMethod = varianceMethod,
        design = design,
        normalApproximation = normalApproximation,
        meanRatio = meanRatio,
        thetaH0 = thetaH0,
        alternative = alternative,
        stDev = stDev,
        directionUpper = directionUpper,
        maxNumberOfSubjects = maxNumberOfSubjects,
        groups = groups,
        allocationRatioPlanned = allocationRatioPlanned,
        ...
    )

    if (resolveFutilityBounds) {
        if (!designPlan$normalApproximation) {
            .assertMeansTPowerFutilitySupported(designPlan)
        }
        .resolvePowerFutility(designPlan, "getPowerMeans")
    }
    powerAndAverageSampleNumber <- if (.usesHeterogeneousPooledMeans(designPlan)) {
        .getPooledMeansPower(designPlan)
    } else {
        theta <- .getMeansPowerDrift(designPlan)
        getPowerAndAverageSampleNumber(design, theta = theta, nMax = maxNumberOfSubjects)
    }

    designPlan$effect <- designPlan$alternative - designPlan$thetaH0

    designPlan$expectedNumberOfSubjects <- powerAndAverageSampleNumber$averageSampleNumber
    designPlan$overallReject <- powerAndAverageSampleNumber$overallReject
    designPlan$rejectPerStage <- powerAndAverageSampleNumber$rejectPerStage
    designPlan$futilityStop <- powerAndAverageSampleNumber$overallFutility
    designPlan$futilityPerStage <- powerAndAverageSampleNumber$futilityPerStage
    designPlan$earlyStop <- powerAndAverageSampleNumber$overallEarlyStop

    parameterNames <- c("overallReject")
    if (design$kMax > 1) {
        parameterNames <- c(
            parameterNames,
            "expectedNumberOfSubjects",
            "rejectPerStage",
            "futilityStop",
            "futilityPerStage",
            "earlyStop"
        )
    }
    for (parameterName in parameterNames) {
        designPlan$.setParameterType(parameterName, C_PARAM_GENERATED)
    }

    .addNumberOfSubjectsToPowerResult(designPlan)
    .addEffectScaleBoundaryDataToDesignPlan(designPlan)
    .hideFutilityStopsIfNotApplicable(designPlan)

    return(designPlan)
}

.setMeansVarianceMethod <- function(designPlan, varianceMethod, functionName) {
    .assertIsSingleCharacter(varianceMethod, "varianceMethod")
    methods <- c("auto", "pooled", "welch")
    if (inherits(designPlan, "SimulationResultsMeans")) {
        methods <- c(methods, "legacy")
    }
    if (!varianceMethod %in% methods) {
        stopIllegalArgument("Unknown variance method ", sQuote(varianceMethod), ".",
            functionName = functionName, parameter = "varianceMethod", value = varianceMethod,
            constraint = paste(methods, collapse = ", "), context = list(allowedValues = methods),
            diagnosticId = "planning.means_variance_method"
        )
    }
    applicable <- designPlan$groups == 2L && !designPlan$normalApproximation
    if (!applicable && varianceMethod != "auto") {
        stopConflictingArguments("An explicit variance method requires a two-sample t plan.",
            functionName = functionName,
            parameter = "varianceMethod",
            value = varianceMethod,
            relatedParameter = c("groups", "normalApproximation"),
            relatedValue = list(
                groups = designPlan$groups,
                normalApproximation = designPlan$normalApproximation
            ),
            constraint = "two groups with normalApproximation = FALSE",
            diagnosticId = "planning.means_variance_method_applicability"
        )
    }
    if (varianceMethod == "pooled" && length(unique(designPlan$stDev)) > 1L &&
            !inherits(designPlan, "SimulationResultsMeans")) {
        supportedPower <- designPlan$.isPowerObject() && designPlan$.design$sided == 1L &&
            (.isTrialDesignFixed(designPlan$.design) ||
                (.isTrialDesignInverseNormal(designPlan$.design) && designPlan$.design$kMax %in% 2:10))
        if (!supportedPower) {
            stopConflictingArguments(
                "Pooled t planning requires equal planned standard deviations ",
                "except for one-sided power in fixed designs or inverse normal designs with two to ten stages.",
                functionName = functionName,
                parameter = "varianceMethod",
                value = varianceMethod,
                relatedParameter = "stDev",
                relatedValue = designPlan$stDev,
                constraint = paste0(
                    "equal planned SDs or one-sided power in fixed ",
                    "designs or inverse normal designs with two to ten stages"
                ),
                context = list(
                    design = .getClassName(designPlan$.design),
                    kMax = designPlan$.design$kMax,
                    sided = designPlan$.design$sided
                ),
                diagnosticId = "planning.means_pooled_equal_variance"
            )
        }
    }
    .setValueAndParameterType(designPlan, "varianceMethod", varianceMethod, "auto")
    if (!applicable) {
        designPlan$.setParameterType("varianceMethod", C_PARAM_NOT_APPLICABLE)
    }
}

.usesHeterogeneousPooledMeans <- function(designPlan) {
    return(inherits(designPlan, c("TrialDesignPlanMeans", "SimulationResultsMeans")) &&
        identical(designPlan$varianceMethod, "pooled") &&
        length(unique(designPlan$stDev)) > 1L)
}

.usesWelchDegreesOfFreedom <- function(designPlan) {
    return(designPlan$groups == 2L &&
        !identical(designPlan$varianceMethod, "pooled") &&
        !identical(designPlan$varianceMethod, "legacy") &&
        (identical(designPlan$varianceMethod, "welch") || length(unique(designPlan$stDev)) == 2L))
}

.getMeansTDegreesOfFreedom <- function(designPlan, n, allocation = designPlan$allocationRatioPlanned) {
    if (!.usesWelchDegreesOfFreedom(designPlan)) {
        return(n - designPlan$groups)
    }
    sizes <- .getNumberOfSubjectsTwoSample(n, allocation)
    controlWeight <- 1
    if (isTRUE(designPlan$meanRatio)) {
        controlWeight <- designPlan$thetaH0
    }
    return(.getWelchDegreesOfFreedom(sizes$n1, sizes$n2, designPlan$stDev, controlWeight))
}

.getWelchDegreesOfFreedom <- function(n1, n2, stDev, controlWeight = 1) {
    stDev <- rep_len(stDev, 2L)
    v1 <- stDev[1L]^2 / n1
    v2 <- (controlWeight * stDev[2L])^2 / n2
    weight <- v1 / (v1 + v2)
    df <- 1 / (weight^2 / (n1 - 1) + (1 - weight)^2 / (n2 - 1))
    df[n1 <= 1 | n2 <= 1] <- NA_real_
    return(df)
}

.getMeansTBoundaryDegreesOfFreedom <- function(designPlan, stages) {
    if (inherits(designPlan, "SimulationResultsMeans")) {
        allocation <- .getCumulativeMeansSimulationAllocation(designPlan, stages)
        return(matrix(.getMeansTDegreesOfFreedom(
            designPlan,
            designPlan$plannedSubjects[stages], allocation
        ), ncol = 1L))
    }
    n <- designPlan$.design$informationRates[stages] %*% t(designPlan$maxNumberOfSubjects)
    useWelch <- designPlan$.isPowerObject() ||
        isTRUE(designPlan$.design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES)
    if (.usesWelchDegreesOfFreedom(designPlan) && (useWelch ||
            identical(designPlan$varianceMethod, "welch"))) {
        return(.getMeansTDegreesOfFreedom(designPlan, n))
    }
    # Other t plans retain their pooled boundary convention.
    return(pmax(n - designPlan$groups, 1e-04))
}

.getMeansStandardizedEffect <- function(designPlan, alternative = designPlan$alternative) {
    stDev <- rep_len(designPlan$stDev, designPlan$groups)
    effect <- alternative - designPlan$thetaH0
    if (designPlan$groups == 1L) {
        theta <- effect / stDev
    } else {
        ratio <- designPlan$allocationRatioPlanned
        variance <- stDev[2L]^2
        if (designPlan$meanRatio) {
            variance <- variance * designPlan$thetaH0^2
        }
        theta <- sqrt(ratio / (1 + ratio)) * effect / sqrt(stDev[1L]^2 + ratio * variance)
    }
    if (isFALSE(designPlan$directionUpper)) {
        theta <- -theta
    }
    return(theta)
}

# Conditional on V ~ chi-squared(df), the noncentral t failure probability
# is E[Phi(critical * sqrt(V / df) - noncentrality)]. Split at V = 4 * df
# and use the chi-squared Chernoff bound on its upper tail. Both terms bound
# all larger sample sizes at fixed allocation under a favorable alternative.
.getMeansTFailureProbabilityBound <- function(noncentrality, df, critical) {
    return(pmin(1, stats::pnorm(2 * pmax(0, critical) - noncentrality) +
        exp(-df * (3 - log(4)) / 2)))
}

.getMeansPowerDrift <- function(designPlan, alternative = designPlan$alternative) {
    theta <- .getMeansStandardizedEffect(designPlan, alternative)
    if (designPlan$normalApproximation) {
        return(theta)
    }

    n <- designPlan$maxNumberOfSubjects
    df <- .getMeansTDegreesOfFreedom(designPlan, n)

    # Match the final fixed-design t-test power on the canonical Z scale.
    alpha <- designPlan$.design$alpha / designPlan$.design$sided
    critical <- sign(theta) * stats::qt(1 - alpha, df)
    noncentrality <- theta * sqrt(n)
    probability <- stats::pt(critical, df, ncp = noncentrality)
    # The noncentral t CDF can lose accuracy in the extreme left tail.
    # Enforce its analytic upper bound in power and sample size alike.
    probability <- ifelse(noncentrality > 0,
        pmin(probability, .getMeansTFailureProbabilityBound(noncentrality, df, critical)), probability
    )
    return((sign(theta) * .getOneMinusQNorm(alpha) - .getQNorm(probability)) / sqrt(n))
}

.assertMeansTFutilityModel <- function(designPlan) {
    if (designPlan$groups == 2L) {
        if (designPlan$meanRatio && designPlan$.design$futilityBoundsScale == "treatmentEffect") {
            active <- is.na(designPlan$.design$futilityStops) | designPlan$.design$futilityStops
            .assertIsInOpenInterval(designPlan$.design$futilityBounds[active], 
                "futilityBounds", lower = 0, upper = Inf)
        }
        .assertIsInOpenInterval(designPlan$allocationRatioPlanned, "allocationRatioPlanned",
            lower = 0, upper = Inf
        )
    }
}

.getFirstMeansTAnalysis <- function(design) {
    efficacy <- .getNoEarlyEfficacyZeroCorrectedValues(design, rep(TRUE, design$kMax))
    if (!anyNA(design$efficacyStops)) {
        efficacy <- efficacy & c(design$efficacyStops, TRUE)
    }
    futility <- rep_len(design$futilityStops, design$kMax - 1L)
    return(which(efficacy | c(is.na(futility) | futility, FALSE))[1L])
}

.assertMeansTPowerFutilitySupported <- function(designPlan) {
    .assertMeansTFutilityModel(designPlan)
    design <- designPlan$.design
    limiting <- .getLimitingMeansTAnalysis(designPlan)
    stage <- limiting$stage
    n <- designPlan$maxNumberOfSubjects * limiting$rate
    if (designPlan$groups == 2L) {
        counts <- .getNumberOfSubjectsTwoSample(n, designPlan$allocationRatioPlanned)
        if (.usesWelchDegreesOfFreedom(designPlan) && min(counts$n1, counts$n2) <= 1) {
            stopConflictingArguments("Welch degrees of freedom require more than one subject per group ",
                "at the limiting analysis.",
                functionName = "getPowerMeans", 
                parameter = "maxNumberOfSubjects", 
                value = designPlan$maxNumberOfSubjects,
                relatedParameter = "allocationRatioPlanned", 
                relatedValue = designPlan$allocationRatioPlanned,
                constraint = "both planned group sizes strictly greater than one at the limiting analysis",
                context = list(stage = stage, subjects1 = counts$n1, subjects2 = counts$n2),
                diagnosticId = "futility.means_welch_group_sizes"
            )
        }
        if (min(counts$n1, counts$n2) < 1) {
            stopConflictingArguments("The limiting t analysis requires at least one subject per group.",
                functionName = "getPowerMeans", 
                parameter = "maxNumberOfSubjects", 
                value = designPlan$maxNumberOfSubjects,
                relatedParameter = "allocationRatioPlanned", 
                relatedValue = designPlan$allocationRatioPlanned,
                constraint = "at least one planned subject in each group at the limiting analysis",
                context = list(stage = stage, subjects1 = counts$n1, subjects2 = counts$n2),
                diagnosticId = "futility.means_t_group_sizes"
            )
        }
    }
    if (n <= designPlan$groups) {
        stopArgumentOutOfRange("The limiting analysis requires positive t degrees of freedom.",
            functionName = "getPowerMeans", 
            parameter = "maxNumberOfSubjects", 
            value = designPlan$maxNumberOfSubjects,
            relatedParameter = "informationRates", 
            relatedValue = design$informationRates,
            lowerBound = designPlan$groups / limiting$rate,
            constraint = "planned sample size used in the transformation strictly greater than the number of groups",
            context = list(stage = stage, groups = designPlan$groups, subjects = n),
            diagnosticId = "futility.means_positive_t_df"
        )
    }
}
