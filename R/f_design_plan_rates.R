## |
## |  rpact: Confirmatory Adaptive Clinical Trial Design and Analysis
## |  This file is part of the rpact R package.
## |
## |  RPACT â€” Statistical Tools for Drug Development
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

.getSampleSizeFixedRates <- function(
        ...,
        alpha,
        beta,
        sided,
        normalApproximation,
        conservative,
        riskRatio,
        thetaH0,
        pi1,
        pi2,
        directionUpper,
        groups,
        allocationRatioPlanned) {
    if (groups == 1) {
        nFixed <- rep(NA_real_, length(pi1))

        for (i in seq_len(length(pi1))) {
            effect <- pi1[i] - thetaH0
            if (normalApproximation) {
                nFixed[i] <- (.getOneMinusQNorm(alpha / sided) *
                    sqrt(thetaH0 * (1 - thetaH0)) +
                    .getOneMinusQNorm(beta) * sqrt(pi1[i] * (1 - pi1[i])))^2 /
                    effect^2
            } else {
                lowerTail <- isFALSE(directionUpper)
                if (is.na(directionUpper)) {
                    lowerTail <- effect < 0
                }
                iterations <- 1
                nup <- 2
                while (
                    (stats::pbinom(
                        stats::qbinom(alpha, nup, thetaH0, lower.tail = lowerTail) - as.integer(lowerTail),
                        nup,
                        pi1[i],
                        lower.tail = lowerTail
                    ) <
                        1 - beta) &&
                        (iterations <= 50)
                ) {
                    nup <- 2 * nup
                    iterations <- iterations + 1
                }
                if (iterations > 50) {
                    nFixed[i] <- Inf
                } else {
                    tryCatch(
                        if (conservative) {
                            nFixed[i] <- max(which(
                                stats::pbinom(
                                    stats::qbinom(alpha, (1:(2 * nup)), thetaH0, lower.tail = lowerTail) -
                                        as.integer(lowerTail),
                                    (1:(2 * nup)),
                                    pi1[i],
                                    lower.tail = lowerTail
                                ) <
                                    1 - beta
                            )) +
                                1
                        } else {
                            nFixed[i] <- min(which(
                                stats::pbinom(
                                    stats::qbinom(alpha, (1:nup), thetaH0, lower.tail = lowerTail) -
                                        as.integer(lowerTail),
                                    (1:nup),
                                    pi1[i],
                                    lower.tail = lowerTail
                                ) >=
                                    1 - beta
                            ))
                        },
                        error = function(e) {
                            nFixed[i] <<- NA_real_
                        },
                        warning = function(e) {
                            nFixed[i] <<- NA_real_
                        }
                    )
                }
            }
        }

        return(list(
            alpha = alpha,
            beta = beta,
            sided = sided,
            groups = groups,
            thetaH0 = thetaH0,
            pi1 = pi1,
            normalApproximation = normalApproximation,
            conservative = conservative,
            nFixed = nFixed
        ))
    }

    if (groups == 2) {
        n1Fixed <- rep(NA_real_, length(pi1))
        n2Fixed <- rep(NA_real_, length(pi1))
        nFixed <- rep(NA_real_, length(pi1))
        if (allocationRatioPlanned == 0) {
            allocationRatioPlannedVec <- rep(NA_real_, length(pi1))
        }

        for (i in seq_len(length(pi1))) {
            if (!riskRatio) {
                effect <- pi1[i] - pi2 - thetaH0

                # allocationRatioPlanned = 0 provides optimum sample size
                if (allocationRatioPlanned == 0) {
                    allocationRatioPlannedVec[i] <- stats::optimize(
                        function(x) {
                            fm <- .getFarringtonManningValues(
                                rate1 = pi1[i],
                                rate2 = pi2,
                                theta = thetaH0,
                                allocation = x,
                                method = "diff"
                            )
                            n1 <- (.getOneMinusQNorm(alpha / sided) *
                                sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * x) +
                                .getOneMinusQNorm(beta) * sqrt(pi1[i] * (1 - pi1[i]) + pi2 * (1 - pi2) * x))^2 /
                                effect^2
                            return((1 + x) / x * n1)
                        },
                        interval = c(0, 5),
                        tol = 0.0001
                    )$minimum
                    fm <- .getFarringtonManningValues(
                        rate1 = pi1[i],
                        rate2 = pi2,
                        theta = thetaH0,
                        allocation = allocationRatioPlannedVec[i],
                        method = "diff"
                    )
                    n1Fixed[i] <- (.getOneMinusQNorm(alpha / sided) *
                        sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * allocationRatioPlannedVec[i]) +
                        .getOneMinusQNorm(beta) *
                            sqrt(pi1[i] * (1 - pi1[i]) + pi2 * (1 - pi2) * allocationRatioPlannedVec[i]))^2 /
                        effect^2
                } else {
                    fm <- .getFarringtonManningValues(
                        rate1 = pi1[i],
                        rate2 = pi2,
                        theta = thetaH0,
                        allocation = allocationRatioPlanned,
                        method = "diff"
                    )
                    n1Fixed[i] <- (.getOneMinusQNorm(alpha / sided) *
                        sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * allocationRatioPlanned) +
                        .getOneMinusQNorm(beta) *
                            sqrt(pi1[i] * (1 - pi1[i]) + pi2 * (1 - pi2) * allocationRatioPlanned))^2 /
                        effect^2
                }
            } else {
                effect <- pi1[i] / pi2 - thetaH0

                if (allocationRatioPlanned == 0) {
                    # allocationRatioPlanned = 0 provides optimum sample size
                    allocationRatioPlannedVec[i] <- stats::optimize(
                        function(x) {
                            fm <- .getFarringtonManningValues(
                                rate1 = pi1[i],
                                rate2 = pi2,
                                theta = thetaH0,
                                allocation = x,
                                method = "ratio"
                            )
                            n1 <- (.getOneMinusQNorm(alpha / sided) *
                                sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * x * thetaH0^2) +
                                .getOneMinusQNorm(beta) *
                                    sqrt(
                                        pi1[i] *
                                            (1 - pi1[i]) +
                                            pi2 *
                                                (1 - pi2) *
                                                x *
                                                thetaH0^2
                                    ))^2 /
                                (effect * pi2)^2
                            return((1 + x) / x * n1)
                        },
                        interval = c(0, 5),
                        tol = 0.0001
                    )$minimum
                    fm <- .getFarringtonManningValues(
                        rate1 = pi1[i],
                        rate2 = pi2,
                        theta = thetaH0,
                        allocation = allocationRatioPlannedVec[i],
                        method = "ratio"
                    )
                    n1Fixed[i] <- (.getOneMinusQNorm(alpha / sided) *
                        sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * allocationRatioPlannedVec[i] * thetaH0^2) +
                        .getOneMinusQNorm(beta) *
                            sqrt(
                                pi1[i] * (1 - pi1[i]) + pi2 * (1 - pi2) * allocationRatioPlannedVec[i] * thetaH0^2
                            ))^2 /
                        (effect * pi2)^2
                } else {
                    fm <- .getFarringtonManningValues(
                        rate1 = pi1[i],
                        rate2 = pi2,
                        theta = thetaH0,
                        allocation = allocationRatioPlanned,
                        method = "ratio"
                    )
                    n1Fixed[i] <- (.getOneMinusQNorm(alpha / sided) *
                        sqrt(fm$ml1 * (1 - fm$ml1) + fm$ml2 * (1 - fm$ml2) * allocationRatioPlanned * thetaH0^2) +
                        .getOneMinusQNorm(beta) *
                            sqrt(pi1[i] * (1 - pi1[i]) + pi2 * (1 - pi2) * allocationRatioPlanned * thetaH0^2))^2 /
                        (effect * pi2)^2
                }
            }
        }
        if (allocationRatioPlanned == 0) {
            allocationRatioPlanned <- allocationRatioPlannedVec
        }

        n2Fixed <- n1Fixed / allocationRatioPlanned
        nFixed <- n1Fixed + n2Fixed

        return(list(
            alpha = alpha,
            beta = beta,
            sided = sided,
            groups = groups,
            allocationRatioPlanned = allocationRatioPlanned,
            thetaH0 = thetaH0,
            pi1 = pi1,
            pi2 = pi2,
            normalApproximation = normalApproximation,
            riskRatio = riskRatio,
            n1Fixed = n1Fixed,
            n2Fixed = n2Fixed,
            nFixed = nFixed
        ))
    }
}

.getSampleSizeSequentialRates <- function(fixedSampleSize, designCharacteristics) {
    kMax <- designCharacteristics$.design$kMax
    numberOfSubjects <- matrix(NA_real_, kMax, length(fixedSampleSize$pi1))
    numberOfSubjects1 <- matrix(NA_real_, kMax, length(fixedSampleSize$pi1))
    numberOfSubjects2 <- matrix(NA_real_, kMax, length(fixedSampleSize$pi1))
    maxNumberOfSubjects <- rep(NA_real_, length(fixedSampleSize$pi1))
    expectedNumberOfSubjectsH0 <- rep(NA_real_, length(fixedSampleSize$pi1))
    expectedNumberOfSubjectsH01 <- rep(NA_real_, length(fixedSampleSize$pi1))
    expectedNumberOfSubjectsH1 <- rep(NA_real_, length(fixedSampleSize$pi1))

    informationRates <- designCharacteristics$information / designCharacteristics$shift

    for (i in seq_len(length(fixedSampleSize$pi1))) {
        maxNumberOfSubjects[i] <- fixedSampleSize$nFixed[i] *
            designCharacteristics$inflationFactor

        numberOfSubjects[, i] <- maxNumberOfSubjects[i] *
            c(
                informationRates[1],
                (informationRates[2:kMax] - informationRates[1:(kMax - 1)])
            )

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
            numberOfSubjects1[, i] <- numberOfSubjects[, i] * allocationRatioPlanned / (1 + allocationRatioPlanned)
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
            pi1 = fixedSampleSize$pi1,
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
            pi1 = fixedSampleSize$pi1,
            pi2 = fixedSampleSize$pi2,
            normalApproximation = fixedSampleSize$normalApproximation,
            riskRatio = fixedSampleSize$riskRatio,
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

# Report every affected planning scenario with the rates used for its contrast.
.assertRatesPlanningAlternatives <- function(functionName, groups, riskRatio, pi1, pi2, thetaH0) {
    if (groups == 2L && riskRatio && pi2 == 0) {
        undefined <- which(pi1 == 0)
        if (length(undefined) > 0L) {
            stopConflictingArguments("The risk ratio cannot be calculated. ",
                paste0("Scenario ", undefined, ": 'pi1' = 0 and 'pi2' = 0.", collapse = " "),
                " With 'riskRatio' = TRUE, 'pi1 / pi2' is undefined for these rates.",
                functionName = functionName, parameter = "pi1", value = pi1, relatedParameter = "pi2",
                relatedValue = pi2, constraint = "defined risk ratio in every scenario",
                context = list(scenarios = undefined, riskRatio = riskRatio),
                diagnosticId = "rates.undefined_risk_ratio")
        }
    }
    if (functionName != "getSampleSizeRates") {
        return(invisible(NULL))
    }

    if (groups == 1L) {
        affected <- which(pi1 == thetaH0)
        details <- paste0("'pi1' = ", pi1[affected])
    } else {
        if (riskRatio) {
            effect <- pi1 / pi2
            contrast <- "'pi1 / pi2'"
        } else {
            effect <- pi1 - pi2
            contrast <- "'pi1 - pi2'"
        }
        affected <- which(abs(effect - thetaH0) < 1e-12)
        details <- paste0("'pi1' = ", pi1[affected], " and 'pi2' = ", pi2,
            " give ", contrast, " = ", effect[affected])
    }
    if (length(affected) > 0L) {
        stopConflictingArguments("The sample size cannot be determined at the null effect. ",
            paste0("Scenario ", affected, ": ", details, ", equal to 'thetaH0' = ", thetaH0, ".", collapse = " "),
            functionName = functionName, parameter = "pi1", value = pi1,
            relatedParameter = "thetaH0", relatedValue = thetaH0,
            constraint = "planning alternative must differ from the null in each scenario",
            context = list(scenarios = affected, groups = groups, pi2 = pi2, riskRatio = riskRatio),
            diagnosticId = "planning.alternative_equals_null")
    }
}

#
# note that 'maxNumberOfSubjects' is only applicable for 'objectType' = "power"
#
.createDesignPlanRates <- function(
        ...,
        objectType = c("sampleSize", "power"),
        design,
        riskRatio,
        thetaH0,
        pi1,
        pi2,
        directionUpper,
        maxNumberOfSubjects = NA_real_,
        groups = 2,
        allocationRatioPlanned,
        normalApproximation = TRUE,
        conservative = TRUE) {
    objectType <- match.arg(objectType)
    functionName <- switch(objectType, sampleSize = "getSampleSizeRates", power = "getPowerRates")

    .assertIsTrialDesignInverseNormalOrGroupSequentialOrFixed(design)
    .assertIsValidAlphaAndBeta(design$alpha, design$beta)
    .assertIsValidSidedParameter(design$sided)
    .assertIsValidGroupsParameter(groups)
    .assertIsSingleLogical(conservative, "conservative", naAllowed = TRUE)
    if (is.na(conservative)) {
        conservative <- TRUE
    }
    .assertIsSingleLogical(normalApproximation, "normalApproximation")
    .assertIsSingleLogical(riskRatio, "riskRatio")

    designPlan <- TrialDesignPlanRates$new(
        design = design,
        objectType = objectType)
    
    directionUpper <- .setDirectionUpper(
        designPlan,
        design,
        directionUpper,
        objectType = objectType,
        endpoint = "rates",
        userFunctionCallEnabled = !identical(objectType, "sampleSize"))
    
    pi1 <- .setPi1(designPlan, pi1,
        type = objectType, endpoint = "rates",
        closedInterval = groups == 2L || (objectType == "power" && !normalApproximation))
    pi2 <- .setPi2(designPlan, pi2,
        endpoint = "rates", applyToObject = (groups == 2L), closedInterval = (groups == 2L))

    .assertRatesPlanningAlternatives(functionName, groups, riskRatio, pi1, pi2, thetaH0)
    if (groups == 1L) {
        .assertIsInOpenInterval(thetaH0, "thetaH0", lower = 0, upper = 1)
        if (!normalApproximation && objectType == "sampleSize") {
            .assertExactRatesSided(design, functionName)
        }
    } else if (groups == 2L) {
        requiredNull <- as.numeric(riskRatio)
        if (design$sided == 2 && thetaH0 != requiredNull) {
            stopConflictingArguments("Two-sided testing requires 'thetaH0' = ", requiredNull,
                " for a two-sided comparison of ", ifelse(riskRatio, "risk ratios", "rate differences"),
                " ('sided' = 2, 'riskRatio' = ", riskRatio, "). The supplied value is 'thetaH0' = ", thetaH0, ".",
                functionName = functionName, parameter = "thetaH0", value = thetaH0,
                relatedParameter = c("sided", "riskRatio"), relatedValue = list(design$sided, riskRatio),
                constraint = paste("two-sided superiority null equals", requiredNull),
                diagnosticId = "planning.two_sided_requires_superiority")
        }

        if (!normalApproximation) {
            stopConflictingArguments(
                "Two-group planning requires 'normalApproximation' = TRUE when 'groups' = 2. ",
                "The supplied values are 'groups' = ", groups, " and 'normalApproximation' = ", normalApproximation, ".",
                functionName = functionName,
                parameter = "normalApproximation",
                value = normalApproximation,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "normalApproximation must be TRUE when groups = 2",
                diagnosticId = "rates.two_group_normal_approximation_required"
            )
        }

        if (is.na(allocationRatioPlanned)) {
            allocationRatioPlanned <- C_ALLOCATION_RATIO_DEFAULT
        }

        if (objectType == "sampleSize" && allocationRatioPlanned < 0) {
            stopArgumentOutOfRange("Sample size planning requires 'allocationRatioPlanned' >= 0 for two groups. ",
                "The supplied value is 'allocationRatioPlanned' = ", allocationRatioPlanned, ".",
                functionName = functionName, parameter = "allocationRatioPlanned", value = allocationRatioPlanned,
                lowerBound = 0, constraint = "nonnegative allocation ratio",
                context = list(groups = groups), diagnosticId = "rates.sample_size_nonnegative_allocation_ratio"
            )
        }

        if (riskRatio && thetaH0 <= 0) {
            stopArgumentOutOfRange("Risk-ratio testing requires 'thetaH0' > 0 when 'riskRatio' = TRUE. ",
                "The supplied value is 'thetaH0' = ", thetaH0, ".",
                functionName = functionName, parameter = "thetaH0", value = thetaH0, lowerBound = 0,
                relatedParameter = "riskRatio", relatedValue = riskRatio,
                constraint = "positive null risk ratio", diagnosticId = "rates.positive_null_risk_ratio"
            )
        }
    }

    if (!conservative && (normalApproximation || groups == 2L)) {
        stopConflictingArguments("'conservative' = FALSE is supported only for exact one-sample ",
            "binomial planning. The supplied values are 'groups' = ", groups, ", 'normalApproximation' = ",
            normalApproximation, " and 'conservative' = FALSE. Omit 'conservative' or use its default TRUE.",
            functionName = functionName, parameter = "conservative", value = conservative,
            relatedParameter = c("groups", "normalApproximation"), relatedValue = list(groups, normalApproximation),
            constraint = "conservative = FALSE requires one group and exact planning",
            diagnosticId = "rates.conservative_not_applicable")
    }

    designPlan$criticalValuesPValueScale <- matrix(design$stageLevels, ncol = 1)
    if (design$sided == 2) {
        designPlan$criticalValuesPValueScale <- designPlan$criticalValuesPValueScale * 2
    }
    designPlan$.setParameterType("criticalValuesPValueScale", C_PARAM_NOT_APPLICABLE)

    if (!.isPlanDependentFutilityDesign(design) && .hasApplicableFutilityBounds(design)) {
        designPlan$futilityBoundsPValueScale <-
            matrix(1 - stats::pnorm(.getFutilityBounds(design)), ncol = 1)
        designPlan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)
    }

    if (objectType == "power") {
        if (!is.na(allocationRatioPlanned) && allocationRatioPlanned <= 0) {
            stopArgumentOutOfRange("Power calculation requires 'allocationRatioPlanned' > 0",
                ifelse(groups == 2L, " for two groups", ""), ". The supplied value is 'allocationRatioPlanned' = ",
                allocationRatioPlanned, ".", functionName = "getPowerRates", parameter = "allocationRatioPlanned",
                value = allocationRatioPlanned, lowerBound = 0, constraint = "strictly positive allocation ratio",
                context = list(groups = groups), diagnosticId = "rates.power_positive_allocation_ratio"
            )
        }
        if (length(maxNumberOfSubjects) == 1L && is.na(maxNumberOfSubjects) && !is.nan(maxNumberOfSubjects)) {
            stopMissingArgument("Power calculation requires 'maxNumberOfSubjects'. Supply the planned maximum ",
                ifelse(groups == 2L, "total sample size across both groups.", "sample size."),
                functionName = functionName, parameter = "maxNumberOfSubjects", value = maxNumberOfSubjects,
                constraint = "planned maximum sample size required for power", context = list(groups = groups),
                diagnosticId = "rates.power_sample_size_required")
        }
        .assertIsValidMaxNumberOfSubjects(maxNumberOfSubjects)
        .setValueAndParameterType(designPlan, "maxNumberOfSubjects", maxNumberOfSubjects, NA_real_)

        designPlan$.setParameterType("effect", C_PARAM_DERIVED)
    }

    .setValueAndParameterType(designPlan, "normalApproximation", normalApproximation, TRUE)
    .setValueAndParameterType(designPlan, "conservative", conservative, TRUE)
    if (groups == 2) {
        designPlan$.setParameterType("conservative", C_PARAM_NOT_APPLICABLE)
    }
    .setValueAndParameterType(designPlan, "thetaH0", thetaH0, ifelse(riskRatio, 1, 0))
    .assertIsValidThetaH0(thetaH0, endpoint = "rates", groups = groups, ratioEnabled = riskRatio)
    if (groups == 1) {
        .setValueAndParameterType(designPlan, "pi2", pi2, NA_real_, notApplicableIfNA = TRUE)
        if (designPlan$isUserDefinedParameter("pi2")) {
            warnArgumentIgnored(
                "'pi2' (",
                pi2,
                ") will be ignored ",
                "because it is not applicable for 'groups' = 1",
                parameter = "pi2",
                value = pi2,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "groups must be 2",
                diagnosticId = "planning.two_group_argument_ignored"
            )
        }
        designPlan$.setParameterType("pi2", C_PARAM_NOT_APPLICABLE)

        if (isTRUE(riskRatio)) {
            warnArgumentIgnored(
                "'riskRatio' (",
                riskRatio,
                ") will be ignored ",
                "because it is not applicable for 'groups' = 1",
                parameter = "riskRatio",
                value = riskRatio,
                relatedParameter = "groups",
                relatedValue = groups,
                constraint = "groups must be 2",
                diagnosticId = "planning.two_group_argument_ignored"
            )
        }
        designPlan$.setParameterType("riskRatio", C_PARAM_NOT_APPLICABLE)

        if (length(allocationRatioPlanned) == 1 && !is.na(allocationRatioPlanned)) {
            warnArgumentIgnored(
                "'allocationRatioPlanned' (",
                allocationRatioPlanned,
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
    } else {
        .setValueAndParameterType(designPlan, "riskRatio", riskRatio, FALSE)
        .setValueAndParameterType(
            designPlan,
            "allocationRatioPlanned",
            allocationRatioPlanned,
            C_ALLOCATION_RATIO_DEFAULT
        )
    }
    .setValueAndParameterType(designPlan, "groups", groups, 2)

    return(designPlan)
}

# The final standardized drift is slope * sqrt(N) + correction. The
# variance correction is constant in N and therefore drops out of the
# monotonicity check when solving for sample size.
.getRatesPowerDrift <- function(designPlan) {
    pi1 <- designPlan$pi1
    null <- designPlan$thetaH0
    effect <- pi1 - null
    contrast <- effect
    variance <- pi1 * (1 - pi1)
    nullVariance <- null * (1 - null)
    if (designPlan$groups == 2L) {
        pi2 <- designPlan$pi2
        allocation <- designPlan$allocationRatioPlanned
        method <- "diff"
        weight <- 1
        effect <- pi1 - pi2 - null
        contrast <- effect
        if (designPlan$riskRatio) {
            method <- "ratio"
            weight <- null
            effect <- pi1 / pi2 - null
            contrast <- pi1 - null * pi2
        }
        variance <- (1 + allocation) * (variance / allocation + weight^2 * pi2 * (1 - pi2))
        nullVariance <- numeric(length(pi1))
        for (i in seq_along(pi1)) {
            fm <- .getFarringtonManningValues(pi1[i], pi2, null, allocation, method)
            nullVariance[i] <- (1 + allocation) * (fm$ml1 * (1 - fm$ml1) / allocation +
                weight^2 * fm$ml2 * (1 - fm$ml2))
        }
    }
    directed <- .applyDirectionOfAlternative(contrast, designPlan$directionUpper,
        type = "negateIfLower", phase = "planning")
    correction <- sign(directed) * .getOneMinusQNorm(designPlan$getAlpha() / designPlan$getSided()) *
        (1 - sqrt(nullVariance / variance))
    return(list(effect = effect, slope = directed / sqrt(variance), correction = correction))
}

#' @title
#' Get Power Rates
#'
#' @description
#' Returns the power, stopping probabilities, and expected sample size for testing rates
#' in one or two samples at given maximum sample size.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_groups
#' @param normalApproximation If FALSE, use exact binomial probabilities for a
#'   one-sided, one-group group sequential design or an inverse normal design with two to ten stages. Default is TRUE.
#' @param riskRatio If \code{TRUE}, the power for one-sided
#'        testing of H0: \code{pi1 / pi2 = thetaH0} is calculated, default is \code{FALSE}.
#' @inheritParams param_thetaH0
#' @inheritParams param_pi1_rates
#' @inheritParams param_pi2_rates
#' @inheritParams param_directionUpper
#' @inheritParams param_maxNumberOfSubjects
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the power, stopping probabilities, and expected sample size
#' for testing rates at given maximum sample size.
#' The sample sizes over the stages are calculated according to the specified information rate in the design.
#' In a two treatment groups design, additionally, an allocation ratio = \code{n1 / n2} can be specified
#' where \code{n1} and \code{n2} are the number of subjects in the two treatment groups.
#' If a null hypothesis value thetaH0 != 0 for testing the difference of two rates
#' or \code{thetaH0 != 1} for testing the risk ratio is specified, the
#' formulas according to Farrington & Manning (Statistics in Medicine, 1990) are used (only one-sided testing).
#' Critical bounds and stopping for futility bounds are provided at the effect scale
#' (rate, rate difference, or rate ratio, respectively).
#' For the two-sample case, the calculation here is performed at fixed pi2 as given as argument in the function.
#' By default the calculation uses the normal approximation. For one-sided designs
#' with manual, non-binding futility, the plan converts treatment-effect or effect-estimate
#' limits to interim Z boundaries. A natural rate, difference, or ratio limit is shared
#' across alternatives for fixed control rate and allocation. Two-group Wald effect
#' estimates use the Fisher information for each alternative. The columns of
#' \code{futilityBoundsZValueScale} then follow the order of \code{pi1}.
#'
#' With exact binomial power, cumulative sample sizes are the rounded products of
#' maximum sample size and information rates (nearest integer, ties to even).
#' Each look must add subjects. The design boundaries are retained. The usual
#' effect-scale conversion uses the actual cumulative sample sizes; its Z limits
#' are compared with the directed Z score of the cumulative one-sided binomial p-value
#' in group sequential designs. In inverse normal designs with two to ten stages, each combination test
#' combines the exact binomial Z scores of the independent cohorts observed so far using the original
#' design information weights, including when cumulative sample sizes are rounded.
#' At each interim look, both effect scales use information calculated from the
#' actual cohort sizes and the same inverse normal weights as the combination test.
#' Equality stops for efficacy or futility. The attained null rejection probability
#' can differ from nominal alpha because the event counts are discrete.
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family power functions
#'
#' @template examples_get_power_rates
#'
#' @export
#'
getPowerRates <- function(
        design = NULL,
        ...,
        groups = 2L,
        riskRatio = FALSE,
        thetaH0 = ifelse(riskRatio, 1, 0),
        pi1 = NA_real_,
        pi2 = NA_real_,
        directionUpper = NA,
        maxNumberOfSubjects = NA_real_,
        allocationRatioPlanned = NA_real_,
        normalApproximation = TRUE) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "power", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getPowerRates",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = TRUE
            ),
            ...
        )
    } else {
        .warnInCaseOfUnknownArguments(functionName = "getPowerRates", ...)
        .assertIsTrialDesign(design)
        .warnInCaseOfTwoSidedPowerArgument(...)
        .warnInCaseOfTwoSidedPowerIsDisabled(design)
        design <- .resetPipeOperatorQueue(design)
    }

    planFutility <- !is.null(design$futilityBoundsScale) && design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES
    if (planFutility) {
        design <- design$clone(deep = TRUE)
        design$futilityBoundsZValue <- rep(NA_real_, design$kMax - 1L)
        design$.setParameterType("futilityBoundsZValue", C_PARAM_PLAN_DEPENDENT)
    }

    designPlan <- .createDesignPlanRates(
        objectType = "power",
        normalApproximation = normalApproximation,
        design = design,
        riskRatio = riskRatio,
        thetaH0 = thetaH0,
        pi1 = pi1,
        pi2 = pi2,
        directionUpper = directionUpper,
        maxNumberOfSubjects = maxNumberOfSubjects,
        groups = groups,
        allocationRatioPlanned = allocationRatioPlanned,
        ...
    )

    cumulativeSubjects <- NULL
    if (!normalApproximation) {
        cumulativeSubjects <- .getExactRatesCumulativeSubjects(designPlan)
        designPlan$.setParameterType("conservative", C_PARAM_NOT_APPLICABLE)
    }
    .addNumberOfSubjectsToPowerResult(designPlan, cumulativeSubjects)
    if (normalApproximation) {
        drift <- .getRatesPowerDrift(designPlan)
        designPlan$effect <- drift$effect
        theta <- drift$slope + drift$correction / sqrt(maxNumberOfSubjects)
    } else {
        designPlan$effect <- designPlan$pi1 - designPlan$thetaH0
    }

    if (planFutility) {
        .resolvePowerFutility(designPlan, "getPowerRates")
    }
    if (!normalApproximation) {
        powerAndAverageSampleNumber <- .getExactRatesPower(designPlan)
    } else if (NCOL(designPlan$futilityBoundsZValueScale) > 1L) {
        calculationDesign <- design$clone(deep = TRUE)
        scenarios <- lapply(seq_along(theta), function(i) {
            .setPowerFutilityScenario(calculationDesign, designPlan$futilityBoundsZValueScale[, i])
            return(getPowerAndAverageSampleNumber(calculationDesign, theta = theta[i], nMax = maxNumberOfSubjects))
        })
        powerAndAverageSampleNumber <- list()
        for (field in c("averageSampleNumber", "overallReject", "overallFutility", "overallEarlyStop")) {
            powerAndAverageSampleNumber[[field]] <- vapply(scenarios, function(result) {
                return(result[[field]])
            }, numeric(1L))
        }
        for (field in c("rejectPerStage", "futilityPerStage")) {
            powerAndAverageSampleNumber[[field]] <- do.call(cbind, lapply(scenarios, function(result) {
                return(result[[field]])
            }))
        }
    } else {
        powerAndAverageSampleNumber <- getPowerAndAverageSampleNumber(design, theta = theta, nMax = maxNumberOfSubjects)
    }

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

    .addEffectScaleBoundaryDataToDesignPlan(designPlan)
    .hideFutilityStopsIfNotApplicable(designPlan)

    return(designPlan)
}

#' @title
#' Get Sample Size Rates
#'
#' @description
#' Returns the sample size for testing rates in one or two samples.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_groups
#' @param normalApproximation If \code{FALSE}, the sample size
#'        for the case of one treatment group is calculated exactly using the binomial distribution,
#'        default is \code{TRUE}.
#' @param conservative For the case of one treatment group and \code{normalApproximation = FALSE}, if
#'        \code{TRUE}, the sample size is calculated such that for larger sample size
#'        than the calculated, the power is larger than 1 - beta, for \code{conservative = FALSE}, the minimum
#'        sample size, for which power exceeds 1 - beta is calculated, default is \code{TRUE}.
#' @param riskRatio If \code{TRUE}, the sample size for one-sided
#'        testing of H0: \code{pi1 / pi2 = thetaH0} is calculated, default is \code{FALSE}.
#' @inheritParams param_thetaH0
#' @inheritParams param_pi1_rates
#' @inheritParams param_pi2_rates
#' @inheritParams param_directionUpper
#' @inheritParams param_allocationRatioPlanned_sampleSize
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the stage-wise and maximum sample size for testing rates.
#' In a two treatment groups design, additionally, an allocation ratio = \code{n1 / n2} can be specified
#' where \code{n1} and \code{n2} are the number of subjects in the two treatment groups.
#' If a null hypothesis value thetaH0 != 0 for testing the difference of two rates or
#' thetaH0 != 1 for testing the risk ratio is specified, the sample size
#' formula according to Farrington & Manning (Statistics in Medicine, 1990) is used.
#' Critical bounds and stopping for futility bounds are provided at the effect scale
#' (rate, rate difference, or rate ratio, respectively) for each sample size calculation separately.
#' For the two-sample case, the calculation here is performed at fixed pi2 as given as argument
#' in the function.
#' With normal approximation and one-sided, non-binding futility on the \code{treatmentEffect}
#' or \code{effectEstimate} scale, the sample size is solved separately for each \code{pi1}.
#' With two to ten analyses, a nonmonotone rule returns the smallest admissible continuous total sample size
#' for each rate and all intervals attaining target power in \code{targetPowerIntervals}.
#' With more than ten analyses the rule must be monotone. Two groups require a fixed positive allocation ratio.
#' Columns of \code{futilityBoundsZValueScale} contain the interim Z limits at the corresponding sample sizes.
#' For a one-sided, one-sample group sequential design or an inverse normal design with two to ten stages
#' with non-binding futility on either effect scale,
#' \code{normalApproximation = FALSE} and \code{conservative = FALSE} search integer total sample sizes
#' in ascending order for each alternative. Cumulative sizes are \code{round(N * informationRates)};
#' each stage must add at least one subject. The first admissible size attaining at least \code{1 - beta}
#' under the exact binomial test is returned. Inverse normal designs combine the exact
#' p-values of the independent cohorts using the original design weights.
#' Set the positive integer option
#' \code{rpact.exactRatesSearchLimit} to change the inclusive search limit (default 1000 subjects).
#' If any alternative has no admissible solution within this limit, the calculation raises an error.
#' For a fully searched finite design range the message reports the supplied futility bounds and scale,
#' and the highest attainable power per unsuccessful alternative (power at the design maximum for conservative planning).
#' For group sequential and two- to ten-stage inverse normal designs, \code{conservative = TRUE} returns \code{targetPowerIntervals} with the smallest total
#' maintaining target power at every larger admissible total for each alternative. A positive
#' active directed futility bound gives a finite design maximum.
#' Rounded cohorts can leave gaps in the admissible totals. With nonpositive or disabled interim limits,
#' the upper endpoint is \code{Inf} and \code{upperAtDesignLimit} is false.
#' For group sequential designs, one-sided Hoeffding bounds use cumulative counts. For inverse normal designs
#' they use the independent cohort counts. With multiple interim analyses, lower bounds on the rounded cohort
#' sizes certify every larger admissible total even if an interior cohort shrinks. Sufficiently large local
#' Z scores clear interim futility and their weighted sum exceeds the final efficacy boundary.
#' For four or more inverse normal stages, Bernoulli concentration bounds can tighten the cohort
#' requirements. During the backward search, rounding weighted scores down gives a lower bound
#' on power. Candidates not certified by this bound and all reported powers use exact binomial probabilities.
#' From a total certifying all larger sizes, or the finite design maximum, exact binomial
#' power determines the minimum by backward search.
#' The search limit must cover the finite design maximum or an admissible certified starting total
#' for every alternative. An insufficient limit raises an error even if a solution exists.
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family sample size functions
#'
#' @template examples_get_sample_size_rates
#'
#' @export
#'
getSampleSizeRates <- function(
        design = NULL,
        ...,
        groups = 2L,
        normalApproximation = TRUE,
        conservative = TRUE,
        riskRatio = FALSE,
        thetaH0 = ifelse(riskRatio, 1, 0),
        pi1 = NA_real_,
        pi2 = NA_real_,
        directionUpper = NA,
        allocationRatioPlanned = NA_real_) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "sampleSize", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSampleSizeRates",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = FALSE
            ),
            ...
        )
    } else {
        .assertIsTrialDesign(design)
        .warnInCaseOfUnknownArguments(functionName = "getSampleSizeRates", ...)
        .warnInCaseOfTwoSidedPowerArgument(...)
        design <- .resetPipeOperatorQueue(design)
    }

    if (!is.null(design$futilityBoundsScale) && design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES) {
        design <- design$clone(deep = TRUE)
        design$futilityBoundsZValue <- rep(NA_real_, design$kMax - 1L)
        design$.setParameterType("futilityBoundsZValue", C_PARAM_PLAN_DEPENDENT)
    }
    designPlan <- .createDesignPlanRates(
        objectType = "sampleSize",
        design = design,
        normalApproximation = normalApproximation,
        conservative = conservative,
        riskRatio = riskRatio,
        thetaH0 = thetaH0,
        pi1 = pi1,
        pi2 = pi2,
        groups = groups,
        directionUpper = directionUpper,
        allocationRatioPlanned = allocationRatioPlanned,
        ...
    )

    if (.isPlanDependentFutilityDesign(design)) {
        .assertSampleSizeFutilitySupported(designPlan, "getSampleSizeRates")
        .setDirectionUpperDesignPlan(designPlan)
        if (!normalApproximation) {
            sequential <- .getExactRatesSampleSize(designPlan)
            return(.calculateSampleSizeMeansAndRates(designPlan, sequential))
        }
    }
    return(.calculateSampleSizeMeansAndRates(designPlan))
}
