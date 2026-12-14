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

## Original authors: Gernot Wassmer, PhD, Tobias Muetze, PhD, and Friedrich Pahlke, PhD

#'
#' Warn in Case of Extreme Allocation Ratios
#'
#' @description
#' This function generates a warning if the difference between two allocation ratios
#' exceeds a predefined threshold, indicating that the allocation scheme might yield
#' unreliable results.
#'
#' @param allocation1 A numeric value representing the allocation ratio for group 1.
#' @param allocation2 A numeric value representing the allocation ratio for group 2.
#'
#' @details
#' The function checks the absolute difference between `allocation1` and `allocation2`.
#' If the difference is greater than 4, a warning is issued to inform the user that
#' the chosen allocation scheme might lead to unreliable results.
#'
#' @return
#' This function does not return a value. It is used for its side effect of generating a warning.
#'
#' @examples
#' \dontrun{
#' .warnInCaseOfExtremeAllocationRatios(6, 1) # Generates a warning
#' .warnInCaseOfExtremeAllocationRatios(3, 2) # No warning
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
.warnInCaseOfExtremeAllocationRatios <- function(allocation1, allocation2) {
    if (abs(allocation1 - allocation2) > 4) {
        warnNotValidated(
            "Choice of allocation scheme ('allocation1' = ",
            allocation1,
            ", 'allocation2' = ",
            allocation2,
            ") might yield unreliable results",
            diagnosticId = "counts.allocation_not_validated"
        )
    }
}

#'
#' Generate Single Recruitment Time
#'
#' @description
#' This function calculates the recruitment time for a single subject based on the given fraction,
#' accrual time, and subject fractions.
#'
#' @param fraction A numeric value representing the fraction of subjects recruited.
#' @param accrualTime A numeric vector representing the accrual time intervals.
#' @param subjectFractions A numeric vector representing the cumulative fractions of subjects recruited
#' at each accrual time interval.
#'
#' @details
#' The function determines the recruitment time for a subject by comparing the given fraction to the
#' cumulative subject fractions. If the fraction falls within a specific interval, the recruitment time
#' is calculated proportionally within that interval.
#'
#' @return
#' A numeric value representing the recruitment time for the subject. Returns \code{NA_real_} if the
#' fraction does not fall within the defined intervals.
#'
#' @examples
#' \dontrun{
#' accrualTime <- c(0, 5, 10)
#' subjectFractions <- c(0.2, 0.7, 1.0)
#' .generateSingleRecruitmentTimes(0.5, accrualTime, subjectFractions)
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
.generateSingleRecruitmentTimes <- function(fraction, accrualTime, subjectFractions) {
    if (fraction <= subjectFractions[1]) {
        return(accrualTime[1] / subjectFractions[1] * fraction)
    }

    for (i in 2:length(accrualTime)) {
        if (fraction <= subjectFractions[i]) {
            return(
                accrualTime[i] +
                    (accrualTime[i] - accrualTime[i - 1]) /
                        (subjectFractions[i] - subjectFractions[i - 1]) *
                        (fraction - subjectFractions[i])
            )
        }
    }

    return(NA_real_)
}

#'
#' Generate Recruitment Times
#'
#' @description
#' This function generates recruitment times for subjects based on the given allocation ratio,
#' accrual time, and accrual intensity. It also assigns treatments to subjects based on the allocation ratio.
#'
#' @param allocationRatio A numeric value representing the planned allocation ratio between two groups.
#' @param accrualTime A numeric vector representing the accrual time intervals.
#' @param accrualIntensity A numeric vector representing the accrual intensity for each accrual time interval.
#'
#' @details
#' The function calculates the recruitment times for subjects by dividing the accrual time into intervals
#' and using the accrual intensity to determine the number of subjects recruited in each interval.
#' It also assigns treatments to subjects based on the allocation ratio, ensuring that the allocation
#' scheme is followed. A warning is generated if the allocation ratio is extreme.
#'
#' @return
#' A data frame containing:
#' \itemize{
#'   \item \code{treatments}: A numeric vector indicating the treatment group for each subject.
#'   \item \code{recruit}: A numeric vector representing the recruitment time for each subject.
#' }
#'
#' @examples
#' \dontrun{
#' allocationRatio <- 2
#' accrualTime <- c(0, 5, 10)
#' accrualIntensity <- c(10, 20, 30)
#' recruitmentData <- .generateRecruitmentTimes(allocationRatio, accrualTime, accrualIntensity)
#' print(recruitmentData)
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
.generateRecruitmentTimes <- function(allocationRatio, accrualTime, accrualIntensity) {
    .assertIsSingleNumber(allocationRatio, "allocationRatio")
    accrualTime <- .assertIsNumericVector(accrualTime, "accrualTime")
    accrualIntensity <- .assertIsNumericVector(accrualIntensity, "accrualIntensity")

    if (length(accrualTime) != length(accrualIntensity)) {
        stopRuntimeIssue("length of accrualTime (", length(accrualTime), ") and ",
            "accrualIntensity (", length(accrualIntensity), ") must be identical",
            functionName = ".generateRecruitmentTimes",
            parameter = "accrualTime",
            value = length(accrualTime),
            relatedParameter = "accrualIntensity",
            relatedValue = length(accrualIntensity)
        )
    }

    densityIntervals <- accrualTime
    if (length(densityIntervals) > 1) {
        densityIntervals[2:length(densityIntervals)] <-
            densityIntervals[2:length(densityIntervals)] -
            densityIntervals[1:(length(densityIntervals) - 1)]
        maxNumberOfSubjects <- ceiling(sum(densityIntervals * accrualIntensity))
    } else {
        maxNumberOfSubjects <- ceiling(accrualTime * accrualIntensity)
    }

    subjectFractions <- cumsum(densityIntervals * accrualIntensity) / maxNumberOfSubjects
    subjectFractions[length(accrualTime)] <- 1

    recruit <- numeric()
    for (fraction in (1:maxNumberOfSubjects) / maxNumberOfSubjects) {
        recruit <- c(recruit, .generateSingleRecruitmentTimes(fraction, accrualTime, subjectFractions))
    }

    # to force last value to be last accrualTime
    recruit[length(recruit)] <- accrualTime[length(accrualTime)]

    allocationFraction <- .getFraction(allocationRatio)
    .warnInCaseOfExtremeAllocationRatios(allocationFraction[1L], allocationFraction[2L])
    treatments <- .getCountTreatmentAssignments(maxNumberOfSubjects, allocationFraction)

    return(data.frame(
        treatments = treatments,
        recruit = recruit
    ))
}

# Within a block alternate treatment and control, then fill the larger arm.
.getCountTreatmentAssignments <- function(n, allocationFraction) {
    position <- (seq_len(n) - 1) %% sum(allocationFraction)
    paired <- position < 2 * min(allocationFraction)
    return(ifelse(paired, 1 + position %% 2, which.max(allocationFraction)))
}

#'
#' Calculate Variance Estimate
#'
#' @description
#' This function calculates the variance estimate for count data based on the provided
#' event rates, allocation ratio, overdispersion, and recruitment times for two groups.
#'
#' @param lambda1 A numeric vector representing the event rates for group 1.
#' @param lambda2 A numeric vector representing the event rates for group 2.
#' @param allocation A numeric value representing the allocation ratio between the two groups.
#' @param overdispersion A numeric value representing the overdispersion parameter.
#' @param accrualTime A numeric vector representing the accrual time intervals.
#' @param followUpTime A numeric value representing the follow-up time.
#' @param fixedExposureTime A numeric value representing the fixed exposure time. Default is \code{NA_real_}.
#' @param recruit1 A numeric vector representing the recruitment times for group 1.
#' @param recruit2 A numeric vector representing the recruitment times for group 2.
#'
#' @details
#' The function calculates the variance estimate for two groups. If a fixed exposure time is provided,
#' the variance is calculated using the fixed exposure time and overdispersion. Otherwise, it uses
#' the follow-up time and recruitment times to compute the variance based on the observed event rates.
#'
#' @return
#' A numeric value representing the variance estimate.
#'
#' @examples
#' \dontrun{
#' lambda1 <- c(0.1, 0.2, 0.3)
#' lambda2 <- c(0.15, 0.25, 0.35)
#' allocation <- 1
#' overdispersion <- 0.1
#' accrualTime <- c(0, 5, 10)
#' followUpTime <- 5
#' recruit1 <- c(1, 2, 3)
#' recruit2 <- c(2, 3, 4)
#' variance <- .getVarianceEstimate(
#'     lambda1, lambda2, allocation, overdispersion,
#'     accrualTime, followUpTime, NA_real_, recruit1, recruit2
#' )
#' print(variance)
#' }
#'
#' @keywords internal
#'
#' @noRd
#'
.getVarianceEstimate <- function(
        lambda1,
        lambda2,
        allocation,
        overdispersion,
        accrualTime,
        followUpTime,
        fixedExposureTime,
        recruit1,
        recruit2,
        analysisTime = NULL) {
    if (!is.null(analysisTime)) {
        information <- .getFisherInformationCountDataAtAnalysisTime(lambda1, lambda2, overdispersion,
            fixedExposureTime, analysisTime, recruit1, recruit2)
        return((length(recruit1) + length(recruit2)) / information)
    }
    if (!is.na(fixedExposureTime)) {
        varianceEstimate <- (1 + allocation) *
            (1 / fixedExposureTime * (1 / lambda2 + 1 / (lambda1 * allocation)) + overdispersion * (1 + 1 / allocation))
    } else {
        if (is.na(followUpTime)) {
            stopRuntimeIssue("Cannot calculated variance estimate because follow-up time is NA",
                functionName = ".getVarianceEstimate"
            )
        }
        information <- .getFisherInformationCountDataAtAnalysisTime(
            lambda1, lambda2, overdispersion, fixedExposureTime,
            max(accrualTime) + followUpTime, recruit1, recruit2
        )
        varianceEstimate <- (length(recruit1) + length(recruit2)) / information
    }
    return(varianceEstimate)
}

.getCalendarTime <- function(
        n1,
        n2,
        information,
        shift,
        accrualTime,
        recruit1,
        recruit2,
        fixedExposureTime,
        lambda1,
        lambda2,
        thetaH0,
        overdispersion) {
    if (anyNA(recruit1)) {
        recruit1 <- seq(0, accrualTime, length.out = n1)
    }
    if (anyNA(recruit2)) {
        recruit2 <- seq(0, accrualTime, length.out = n2)
    }
    tryCatch(
        {
            return(
                stats::uniroot(
                    function(x) {
                        if (!is.na(fixedExposureTime)) {
                            timeUnderObservation1 <-
                                pmax(pmin(x - recruit1, fixedExposureTime), 0)
                            timeUnderObservation2 <-
                                pmax(pmin(x - recruit2, fixedExposureTime), 0)
                        } else {
                            timeUnderObservation1 <- pmax(x - recruit1, 0)
                            timeUnderObservation2 <- pmax(x - recruit2, 0)
                        }
                        sumLambda1 <- sum(
                            timeUnderObservation1 * lambda1 / (1 + overdispersion * timeUnderObservation1 * lambda1)
                        )
                        sumLambda2 <- sum(
                            timeUnderObservation2 * lambda2 / (1 + overdispersion * timeUnderObservation2 * lambda2)
                        )
                        return(
                            1 /
                                (1 / sumLambda1 + 1 / sumLambda2) -
                                information * shift / log(lambda1 / lambda2 / thetaH0)^2
                        )
                    },
                    interval = c(0, 10 * max(1, max(accrualTime))),
                    extendInt = "yes",
                    tol = 1e-07
                )$root
            )
        },
        error = function(e) {
            warnNumericalIssue(
                "Failed to calculate the calendar time. ",
                "Fisher information might be bounded, e.g., due to overdispersion > 0",
                diagnosticId = "counts.information_target_unreachable"
            )
        }
    )
    return(NA_real_)
}

.getMaximumSampleSizeTwoGroups <- function(
        allocationRatioPlanned,
        shift,
        accrualTime,
        followUpTime,
        lambda1,
        lambda2,
        thetaH0,
        overdispersion) {
    tryCatch(
        {
            n2 <- stats::uniroot(
                function(y) {
                    n2 <- y
                    n1 <- allocationRatioPlanned * n2
                    timeUnderObservation1 <-
                        pmax(accrualTime + followUpTime - seq(0, accrualTime, length.out = n1), 0)
                    timeUnderObservation2 <-
                        pmax(accrualTime + followUpTime - seq(0, accrualTime, length.out = n2), 0)
                    sumLambda1 <- sum(
                        timeUnderObservation1 * lambda1 / (1 + overdispersion * timeUnderObservation1 * lambda1)
                    )
                    sumLambda2 <- sum(
                        timeUnderObservation2 * lambda2 / (1 + overdispersion * timeUnderObservation2 * lambda2)
                    )
                    return(1 / (1 / sumLambda1 + 1 / sumLambda2) - shift / log(lambda1 / lambda2 / thetaH0)^2)
                },
                interval = c(0, 10^5),
                extendInt = "yes",
                tol = 1e-02
            )$root
            n1 <- ceiling(allocationRatioPlanned * n2)
            n2 <- ceiling(n2)

            # ensure that information is reached (necessary, gscounts does not check!)
            timeUnderObservation1 <- pmax(accrualTime + followUpTime - seq(0, accrualTime, length.out = n1), 0)
            timeUnderObservation2 <- pmax(accrualTime + followUpTime - seq(0, accrualTime, length.out = n2), 0)
            sumLambda1 <- sum(timeUnderObservation1 * lambda1 / (1 + overdispersion * timeUnderObservation1 * lambda1))
            sumLambda2 <- sum(timeUnderObservation2 * lambda2 / (1 + overdispersion * timeUnderObservation2 * lambda2))
            if (1 / (1 / sumLambda1 + 1 / sumLambda2) < shift / log(lambda1 / lambda2 / thetaH0)^2) {
                n2 <- n2 + 1
                n1 <- n1 + 1
            }
            return(list(
                n1 = n1,
                n2 = n2
            ))
        },
        error = function(e) {
            return(list(
                n1 = NA_real_,
                n2 = NA_real_
            ))
        }
    )
}

.getDesignPlanCountData <- function(
        design,
        designCharacteristics,
        objectType,
        sided,
        lambda1,
        lambda2,
        lambda,
        theta,
        thetaH0,
        overdispersion,
        fixedExposureTime,
        accrualTime,
        accrualIntensity,
        followUpTime,
        maxNumberOfSubjects,
        allocationRatioPlanned,
        directionUpper) {
    designPlan <- TrialDesignPlanCountData$new(
        design = design,
        designCharacteristics = designCharacteristics,
        objectType = objectType
    )
    sampleSizeEnabled <- identical(objectType, "sampleSize")

    directionUpper <- .setDirectionUpper(
        designPlan,
        design,
        directionUpper,
        objectType = objectType,
        endpoint = "counts",
        userFunctionCallEnabled = !identical(objectType, "sampleSize"))

    if (sampleSizeEnabled || design$kMax == 1) {
        designPlan$.setParameterType("overallReject", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("rejectPerStage", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("futilityPerStage", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("futilityStop", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("earlyStop", C_PARAM_NOT_APPLICABLE)
    }

    if (!sampleSizeEnabled) {
        designPlan$.setParameterType("power", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("studyTime", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("numberOfSubjects", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("calendarTime", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("studyDuration", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedNumberOfSubjectsH1", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("informationOverStages", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("maxInformation", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH0", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH01", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH1", C_PARAM_NOT_APPLICABLE)
    }

    if (anyNA(allocationRatioPlanned)) {
        allocationRatioPlanned <- C_ALLOCATION_RATIO_DEFAULT
    }

    allocationRatioPlanned <- .assertIsValidAllocationRatioPlannedSampleSize(allocationRatioPlanned, maxNumberOfSubjects)
    .assertIsValidEffectCountData(
        sampleSizeEnabled = sampleSizeEnabled,
        sided = sided,
        lambda1 = lambda1,
        lambda2 = lambda2,
        lambda = lambda,
        theta = theta,
        thetaH0 = thetaH0,
        overdispersion = overdispersion,
        allowMeanRateScenarios = .isPlanDependentFutilityDesign(design)
    )

    if (design$sided == 2 && thetaH0 != 1) {
        stopIllegalArgument("two-sided case is implemented for superiority testing only (i.e., thetaH0 = 1)",
            functionName = ".getDesignPlanCountData",
            diagnosticId = "planning.two_sided_requires_superiority"
        )
    }

    if (!anyNA(theta) && (!is.na(lambda2) || !is.na(lambda))) {
        totalCases <- length(theta)
    } else if (!anyNA(lambda1)) {
        totalCases <- length(lambda1)
    } else {
        totalCases <- 1
    }

    .setValueAndParameterType(designPlan, "lambda1", lambda1, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "lambda2", lambda2, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "lambda", lambda, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "theta", theta, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "thetaH0", thetaH0, C_THETA_H0_COUNTS_DEFAULT, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "overdispersion", overdispersion, 0)
    .setValueAndParameterType(designPlan, "fixedExposureTime", fixedExposureTime, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "accrualTime", accrualTime, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "accrualIntensity", accrualIntensity, NA_real_, notApplicableIfNA = TRUE)
    .setValueAndParameterType(designPlan, "followUpTime", followUpTime, NA_real_, notApplicableIfNA = TRUE)
    if (sampleSizeEnabled && .isPlanDependentFutilityDesign(design) && is.na(fixedExposureTime) &&
            !is.na(maxNumberOfSubjects)) {
        .assertIsInClosedInterval(maxNumberOfSubjects, "maxNumberOfSubjects", lower = 2, upper = .Machine$integer.max)
        .assertIsSingleInteger(maxNumberOfSubjects, "maxNumberOfSubjects", validateType = FALSE)
    }
    .setValueAndParameterType(
        designPlan,
        "maxNumberOfSubjects",
        as.integer(maxNumberOfSubjects),
        NA_integer_,
        notApplicableIfNA = TRUE
    )
    .setValueAndParameterType(
        designPlan,
        "allocationRatioPlanned",
        allocationRatioPlanned,
        C_ALLOCATION_RATIO_DEFAULT
    )

    if (identical(designPlan$allocationRatioPlanned, 0)) {
        designPlan$optimumAllocationRatio <- TRUE
        designPlan$.setParameterType("optimumAllocationRatio", C_PARAM_USER_DEFINED)
    }

    if (!is.na(lambda2) && !anyNA(theta)) {
        lambda1 <- lambda2 * theta
        designPlan$lambda1 <- lambda1
        designPlan$.setParameterType("lambda1", C_PARAM_GENERATED)
    } else if (!anyNA(lambda1) && !anyNA(theta)) {
        lambda2 <- lambda1 / theta
        designPlan$lambda2 <- lambda2
        designPlan$.setParameterType("lambda2", C_PARAM_GENERATED)
    } else if (!is.na(lambda) && !anyNA(theta)) {
        designPlan$.setParameterType("lambda1", C_PARAM_GENERATED)
        designPlan$.setParameterType("lambda2", C_PARAM_GENERATED)
    }

    if (length(accrualTime) == 2 && equals(accrualTime[1], 0, tolerance = 0)) {
        accrualTime <- accrualTime[-1]
        designPlan$accrualTime <- accrualTime
    }

    .assertAreValidParametersCountData(
        sampleSizeEnabled = sampleSizeEnabled,
        simulationEnabled = FALSE,
        fixedExposureTime = fixedExposureTime,
        followUpTime = followUpTime,
        accrualTime = accrualTime,
        accrualIntensity = accrualIntensity,
        maxNumberOfSubjects = maxNumberOfSubjects,
        allowPiecewiseFollowUp = !sampleSizeEnabled && .isPlanDependentFutilityDesign(design)
    )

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

    attr(designPlan, "totalCases") <- totalCases
    return(designPlan)
}

#' @title
#' Get Sample Size Counts
#'
#' @description
#' Returns the sample size for testing the ratio of mean rates
#' of negative binomial distributed event numbers in two samples at given effect.
#'
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_thetaH0
#' @inheritParams param_lambda_counts
#' @inheritParams param_lambda1_counts
#' @inheritParams param_lambda2_counts
#' @inheritParams param_theta_counts
#' @inheritParams param_fixedExposureTime_counts
#' @inheritParams param_accrualTime_counts
#' @inheritParams param_accrualIntensity_counts
#' @inheritParams param_followUpTime_counts
#' @inheritParams param_directionUpper
#' @inheritParams param_maxNumberOfSubjects
#' @inheritParams param_overdispersion_counts
#' @inheritParams param_allocationRatioPlanned_sampleSize
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the information, and stage-wise and maximum sample size for testing mean rates
#' of negative binomial distributed event numbers in two samples at given effect.
#' The sample size calculation is performed either for a fixed exposure time or a variable exposure time with fixed follow-up.
#' For the variable exposure time case, at given maximum sample size the necessary follow-up time is calculated.
#' The planned calendar time of interim stages is calculated if an accrual time is defined.
#' On either effect-based futility scale, a single mean rate (\code{lambda}) can be combined
#' with multiple rate ratios (\code{theta}). The treatment and control rates are derived
#' separately for each scenario using its planned allocation ratio.
#' With fixed exposure and one-sided, non-binding effect-scale futility, each scenario uses
#' the smallest whole allocation block count attaining the target power. For example, a
#' 3:1 ratio allows total sizes 4, 8, 12, and so on. The allocation must be fixed.
#' With two to ten analyses, nonmonotone power is supported. If any scenario requires
#' this search, \code{targetPowerIntervals} reports all continuous intervals attaining
#' target power in each scenario, including intervals containing no whole block.
#' With more analyses, the directed interim limits must be at or below the
#' standardized drift under the alternative.
#' Each column of \code{futilityBoundsZValueScale} gives the directed interim boundaries at
#' the selected sample size for that scenario.
#'
#' With two to ten analyses, variable exposure can be specified by a uniform accrual duration
#' and a fixed follow-up after accrual ends. For each rate scenario,
#' \code{targetPowerBlockIntervals} gives every consecutive run of whole allocation
#' blocks attaining target power, with the corresponding total sample sizes.
#' An infinite upper endpoint denotes an open-ended run.
#' Alternatively, specify a constant or piecewise constant \code{accrualIntensity} and \code{accrualTime}, leaving
#' \code{followUpTime} and \code{maxNumberOfSubjects} unspecified. For each rate scenario the
#' plan finds the earliest final analysis at or after the end of recruitment that attains the
#' target power with admissible futility bounds. The final row of \code{calendarTime} is its time
#' from recruitment start; \code{followUpTime} is the additional time after recruitment, possibly
#' zero. The field \code{studyDuration} is the expected duration allowing for early stopping.
#' With a prespecified total sample size and uniform accrual duration, omit accrual intensity
#' and follow-up time to solve for follow-up. The final allocation block is truncated at the
#' specified total. Recruitment is equally spaced within each group over the accrual period.
#' Additionally, an allocation ratio = \code{n1 / n2} can be specified where \code{n1} and \code{n2} are the number
#' of subjects in the two treatment groups. A null hypothesis value \code{thetaH0} can also be specified.
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family sample size functions
#'
#' @template examples_get_sample_size_counts
#'
#' @export
#'
getSampleSizeCounts <- function(
        design = NULL,
        ...,
        directionUpper = NA,
        lambda1 = NA_real_,
        lambda2 = NA_real_,
        lambda = NA_real_,
        theta = NA_real_,
        thetaH0 = 1,
        overdispersion = 0,
        fixedExposureTime = NA_real_,
        accrualTime = NA_real_,
        accrualIntensity = NA_real_,
        followUpTime = NA_real_,
        maxNumberOfSubjects = NA_integer_,
        allocationRatioPlanned = NA_real_) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "sampleSize", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getSampleSizeCounts",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(design, powerCalculationEnabled = FALSE),
            ...
        )
    } else {
        .assertIsTrialDesignGroupSequentialOrFixed(design)
        .warnInCaseOfUnknownArguments(functionName = "getSampleSizeCounts", ...)
        .warnInCaseOfTwoSidedPowerArgument(...)
        .warnInCaseOfTwoSidedPowerIsDisabled(design)
    }

    kMax <- design$kMax
    informationRates <- design$informationRates
    alpha <- design$alpha
    sided <- design$sided
    beta <- design$beta
    planFutility <- isTRUE(design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES)
    designCharacteristics <- if (planFutility) {
        design <- design$clone(deep = TRUE)
        NULL
    } else {
        getDesignCharacteristics(design)
    }
    shift <- designCharacteristics$shift

    designPlan <- .getDesignPlanCountData(
        design,
        designCharacteristics,
        objectType = "sampleSize",
        sided,
        lambda1,
        lambda2,
        lambda,
        theta,
        thetaH0,
        overdispersion,
        fixedExposureTime,
        accrualTime,
        accrualIntensity,
        followUpTime,
        maxNumberOfSubjects,
        allocationRatioPlanned,
        directionUpper
    )
    totalCases <- attr(designPlan, "totalCases")
    attr(designPlan, "totalCases") <- NULL
    allocationRatioPlanned <- designPlan$allocationRatioPlanned
    lambda1 <- designPlan$lambda1
    lambda2 <- designPlan$lambda2
    accrualTime <- designPlan$accrualTime
    if (length(accrualTime) > 1) {
        accrualTime <- accrualTime[-1]
    }

    if (planFutility) {
        scenarios <- .getCountSampleSizeFutilityScenarios(designPlan, totalCases)
        lambda1 <- designPlan$lambda1
        scenarioControlRates <- rep_len(designPlan$lambda2, totalCases)
    } else if (design$kMax > 1) {
        designPlan$rejectPerStage <- matrix(designCharacteristics$rejectionProbabilities, ncol = 1)
        designPlan$.setParameterType("rejectPerStage", C_PARAM_GENERATED)

        designPlan$futilityPerStage <- matrix(designCharacteristics$futilityProbabilities, ncol = 1)
        designPlan$.setParameterType(
            "futilityPerStage",
            ifelse(
                !all(is.na(designPlan$futilityPerStage)) &&
                    any(designPlan$futilityPerStage > 1e-06, na.rm = TRUE),
                C_PARAM_GENERATED,
                C_PARAM_NOT_APPLICABLE
            )
        )

        designPlan$futilityStop <- sum(designCharacteristics$futilityProbabilities)
        designPlan$.setParameterType(
            "futilityStop",
            ifelse(
                !all(is.na(designPlan$futilityStop)) &&
                    any(designPlan$futilityStop > 1e-06, na.rm = TRUE),
                C_PARAM_GENERATED,
                C_PARAM_NOT_APPLICABLE
            )
        )

        designPlan$earlyStop <- sum(c(
            designCharacteristics$rejectionProbabilities[1:(design$kMax - 1)],
            designPlan$futilityStop
        ))
        designPlan$.setParameterType("earlyStop", C_PARAM_GENERATED)
    } else {
        designPlan$.setParameterType("nFixed", C_PARAM_GENERATED)
    }

    calendarTime <- matrix(NA_real_, kMax, totalCases)
    numberOfSubjects <- matrix(NA_real_, kMax, totalCases)
    informationOverStages <- matrix(NA_real_, kMax, totalCases)
    if (is.na(followUpTime)) {
        studyTime <- rep(NA_real_, totalCases)
    } else {
        studyTime <- accrualTime + followUpTime
    }
    if (length(allocationRatioPlanned) == 1) {
        allocationRatioPlanned <- rep(allocationRatioPlanned, totalCases)
    }
    n1 <- rep(NA_real_, totalCases)
    n2 <- rep(NA_real_, totalCases)
    studyDuration <- rep(NA_real_, totalCases)
    expectedNumberOfSubjectsH1 <- rep(NA_real_, totalCases)

    for (iCase in 1:totalCases) {
        if (planFutility || !is.na(fixedExposureTime)) {
            if (planFutility) {
                scenario <- scenarios[[iCase]]
                lambda2 <- scenarioControlRates[iCase]
                n1[iCase] <- scenario$n1
                n2[iCase] <- scenario$n2
                shift <- scenario$information * log(lambda1[iCase] / lambda2 / thetaH0)^2
            } else {
                if (allocationRatioPlanned[iCase] == 0) {
                    designPlan$.setParameterType("allocationRatioPlanned", C_PARAM_GENERATED)
                    # find optimum allocation ratio
                    allocationRatioPlanned[iCase] <-
                        stats::optimize(
                            function(x) {
                                if (!is.na(lambda) && !anyNA(theta)) {
                                    lambda2 <- (1 + x) * lambda / (1 + x * theta[iCase])
                                    lambda1[iCase] <- lambda2 * theta[iCase]
                                }
                                varianceEstimate <- 1 /
                                    fixedExposureTime *
                                    (1 / lambda2 + 1 / (lambda1[iCase] * x)) +
                                    overdispersion * (1 + 1 / x)
                                n2[iCase] <- (qnorm(1 - alpha / sided) + qnorm(1 - beta))^2 *
                                    varianceEstimate /
                                    log(lambda1[iCase] / lambda2 / thetaH0)^2
                                return(x * n2[iCase] + n2[iCase])
                            },
                            interval = c(0, 5),
                            tol = 1e-05
                        )$minimum
                }

                if (!is.na(lambda) && !anyNA(theta)) {
                    lambda2 <- (1 + allocationRatioPlanned[iCase]) *
                        lambda /
                        (1 + allocationRatioPlanned[iCase] * theta[iCase])
                    lambda1[iCase] <- lambda2 * theta[iCase]
                } else if (!is.na(lambda) && !anyNA(lambda1)) {
                    lambda2 <- ((1 + allocationRatioPlanned[iCase]) * lambda) / (allocationRatioPlanned[iCase] * lambda1[iCase])
                } else if (!is.na(lambda) && !anyNA(lambda2)) {
                    lambda1 <- ((1 + allocationRatioPlanned[iCase]) * lambda - lambda2) / allocationRatioPlanned[iCase]
                }

                # method 2 of Zhu & Lakkis (2013), coincides with Friede & Schmidli (2010)
                varianceEstimate <- 1 /
                    fixedExposureTime *
                    (1 / lambda2 + 1 / (lambda1[iCase] * allocationRatioPlanned[iCase])) +
                    overdispersion * (1 + 1 / allocationRatioPlanned[iCase])
                n2[iCase] <- designCharacteristics$inflationFactor *
                    (qnorm(1 - alpha / sided) + qnorm(1 - beta))^2 *
                    varianceEstimate /
                    log(lambda1[iCase] / lambda2 / thetaH0)^2

                n1[iCase] <- allocationRatioPlanned[iCase] * n2[iCase]
                n2[iCase] <- ceiling(n2[iCase])
                n1[iCase] <- ceiling(n1[iCase])
            }

            if (planFutility && !is.null(scenario$followUp)) {
                recruit1 <- scenario$recruitment$recruit1
                recruit2 <- scenario$recruitment$recruit2
                calendarTime[, iCase] <- scenario$calendarTime
            } else if (!anyNA(accrualTime)) {
                recruit1 <- seq(0, accrualTime, length.out = n1[iCase])
                recruit2 <- seq(0, accrualTime, length.out = n2[iCase])
                if (kMax > 1) {
                    for (k in 1:(kMax - 1)) {
                        calendarTime[k, iCase] <- .getCalendarTime(
                            n1[iCase],
                            n2[iCase],
                            informationRates[k],
                            shift,
                            accrualTime,
                            NA_real_,
                            NA_real_,
                            fixedExposureTime,
                            lambda1[iCase],
                            lambda2,
                            thetaH0,
                            overdispersion
                        )
                    }
                }
                duration <- if (is.na(fixedExposureTime)) {
                    followUpTime
                } else {
                    fixedExposureTime
                }
                calendarTime[kMax, iCase] <- accrualTime + duration
            }
            studyTime[iCase] <- calendarTime[kMax, iCase]
        } else if (!is.na(maxNumberOfSubjects) || !anyNA(accrualIntensity)) {
            if (!is.na(lambda) && !anyNA(theta)) {
                lambda2 <- (1 + allocationRatioPlanned[iCase]) *
                    lambda /
                    (1 + allocationRatioPlanned[iCase] * theta[iCase])
                lambda1[iCase] <- lambda2 * theta[iCase]
            }

            if (!anyNA(accrualIntensity)) {
                # build up general recruitment times
                recruitmentTimes <- .generateRecruitmentTimes(
                    allocationRatioPlanned[iCase],
                    accrualTime,
                    accrualIntensity
                )
                recruit1 <- recruitmentTimes$recruit[recruitmentTimes$treatments == 1]
                recruit2 <- recruitmentTimes$recruit[recruitmentTimes$treatments == 2]

                n1[iCase] <- length(recruit1)
                n2[iCase] <- length(recruit2)
                studyTime[iCase] <- .getCalendarTime(
                    n1[iCase],
                    n2[iCase],
                    informationRates[kMax],
                    shift,
                    accrualTime,
                    recruit1,
                    recruit2,
                    NA_real_,
                    lambda1[iCase],
                    lambda2,
                    thetaH0,
                    overdispersion
                )

                if (kMax > 1) {
                    for (k in 1:(kMax - 1)) {
                        calendarTime[k, iCase] <- .getCalendarTime(
                            n1[iCase],
                            n2[iCase],
                            informationRates[k],
                            shift,
                            accrualTime,
                            recruit1,
                            recruit2,
                            NA_real_,
                            lambda1[iCase],
                            lambda2,
                            thetaH0,
                            overdispersion
                        )
                    }
                }
            } else {
                n2[iCase] <- ceiling(maxNumberOfSubjects / (1 + allocationRatioPlanned[iCase]))
                n1[iCase] <- ceiling(allocationRatioPlanned[iCase] * n2[iCase])
                recruit1 <- seq(0, accrualTime, length.out = n1[iCase])
                recruit2 <- seq(0, accrualTime, length.out = n2[iCase])

                studyTime[iCase] <- .getCalendarTime(
                    n1[iCase],
                    n2[iCase],
                    informationRates[kMax],
                    shift,
                    accrualTime,
                    NA_real_,
                    NA_real_,
                    NA_real_,
                    lambda1[iCase],
                    lambda2,
                    thetaH0,
                    overdispersion
                )

                if (kMax > 1) {
                    for (k in 1:(kMax - 1)) {
                        calendarTime[k, iCase] <- .getCalendarTime(
                            n1[iCase],
                            n2[iCase],
                            informationRates[k],
                            shift,
                            accrualTime,
                            NA_real_,
                            NA_real_,
                            NA_real_,
                            lambda1[iCase],
                            lambda2,
                            thetaH0,
                            overdispersion
                        )
                    }
                }
            }
            calendarTime[kMax, iCase] <- studyTime[iCase]
        } else {
            if (allocationRatioPlanned[iCase] == 0) {
                designPlan$.setParameterType("allocationRatioPlanned", C_PARAM_GENERATED)
                allocationRatioPlanned[iCase] <- stats::optimize(
                    function(x) {
                        if (!is.na(lambda) && !anyNA(theta)) {
                            lambda2 <- (1 + x) * lambda / (1 + x * theta[iCase])
                            lambda1[iCase] <- lambda2 * theta[iCase]
                        }
                        n2[iCase] <- .getMaximumSampleSizeTwoGroups(
                            x,
                            shift,
                            accrualTime,
                            followUpTime,
                            lambda1[iCase],
                            lambda2,
                            thetaH0,
                            overdispersion
                        )$n2
                        return(x * n2[iCase] + n2[iCase])
                    },
                    interval = c(0, 5),
                    tol = 1e-05
                )$minimum
            }

            if (!(is.na(lambda)) && !anyNA(theta)) {
                lambda2 <- (1 + allocationRatioPlanned[iCase]) *
                    lambda /
                    (1 + allocationRatioPlanned[iCase] * theta[iCase])
                lambda1[iCase] <- lambda2 * theta[iCase]
            }

            sampleSizes <- .getMaximumSampleSizeTwoGroups(
                allocationRatioPlanned[iCase],
                shift,
                accrualTime,
                followUpTime,
                lambda1[iCase],
                lambda2,
                thetaH0,
                overdispersion
            )
            n1[iCase] <- sampleSizes$n1
            n2[iCase] <- sampleSizes$n2
            if (!anyNA(accrualTime)) {
                recruit1 <- seq(0, accrualTime, length.out = n1[iCase])
                recruit2 <- seq(0, accrualTime, length.out = n2[iCase])
            }
            if (kMax > 1) {
                for (k in 1:(kMax - 1)) {
                    calendarTime[k, iCase] <- .getCalendarTime(
                        n1[iCase],
                        n2[iCase],
                        informationRates[k],
                        shift,
                        accrualTime,
                        NA_real_,
                        NA_real_,
                        NA_real_,
                        lambda1[iCase],
                        lambda2,
                        thetaH0,
                        overdispersion
                    )
                }
            }
            calendarTime[kMax, iCase] <- accrualTime + followUpTime
        }

        if (!anyNA(calendarTime[, iCase])) {
            studyDuration[iCase] <- calendarTime[kMax, iCase]
            if (kMax > 1) {
                interim <- seq_len(kMax - 1L)
                stopping <- if (planFutility) {
                    designPlan$rejectPerStage[interim, iCase] + designPlan$futilityPerStage[, iCase]
                } else {
                    designCharacteristics$rejectionProbabilities[interim] + designCharacteristics$futilityProbabilities[interim]
                }
                studyDuration[iCase] <- calendarTime[kMax, iCase] -
                    sum(
                        stopping *
                            (calendarTime[kMax, iCase] - calendarTime[1:(kMax - 1), iCase])
                    )
            }
            for (k in 1:kMax) {
                numberOfSubjects[k, iCase] <- length(recruit1[recruit1 <= calendarTime[k, iCase]]) +
                    length(recruit2[recruit2 <= calendarTime[k, iCase]])
            }
            expectedNumberOfSubjectsH1[iCase] <- numberOfSubjects[kMax, iCase]
            if (kMax > 1) {
                expectedNumberOfSubjectsH1[iCase] <- expectedNumberOfSubjectsH1[iCase] -
                    sum(
                        stopping *
                            (numberOfSubjects[kMax, iCase] - numberOfSubjects[1:(kMax - 1), iCase])
                    )
            }
        }
        informationOverStages[, iCase] <-
            shift / log(lambda1[iCase] / lambda2 / thetaH0)^2 * informationRates
    }
    if (length(unique(allocationRatioPlanned)) == 1) {
        allocationRatioPlanned <- allocationRatioPlanned[1]
    }

    designPlan$lambda1 <- lambda1
    if (planFutility) {
        lambda2 <- designPlan$lambda2
    } else {
        designPlan$lambda2 <- lambda2
    }
    designPlan$allocationRatioPlanned <- allocationRatioPlanned

    .setDirectionUpperDesignPlan(designPlan)

    designPlan$calendarTime <- calendarTime
    designPlan$.setParameterType(
        "calendarTime",
        ifelse(!all(is.na(calendarTime)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
    )
    if (!is.na(fixedExposureTime) && anyNA(accrualTime) && all(is.na(calendarTime))) {
        .logDebug("The calendar time was not calculated due to missing accrual time")
    }

    designPlan$studyTime <- studyTime
    designPlan$.setParameterType(
        "studyTime",
        ifelse(all(is.na(calendarTime)) && !all(is.na(studyTime)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
    )

    designPlan$numberOfSubjects <- numberOfSubjects
    designPlan$.setParameterType(
        "numberOfSubjects",
        ifelse(
            (kMax > 1) && !all(is.na(calendarTime)) && !all(is.na(accrualTime)),
            C_PARAM_GENERATED,
            C_PARAM_NOT_APPLICABLE
        )
    )

    designPlan$studyDuration <- studyDuration
    designPlan$.setParameterType("studyDuration",
        ifelse(!all(is.na(calendarTime)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE))
    .addDeprecatedFieldValues(designPlan, "expectedStudyDurationH1", designPlan$studyDuration)

    designPlan$expectedNumberOfSubjectsH1 <- expectedNumberOfSubjectsH1
    designPlan$.setParameterType(
        "expectedNumberOfSubjectsH1",
        ifelse(!all(is.na(calendarTime)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
    )

    if (!is.na(maxNumberOfSubjects)) {
        designPlan$.setParameterType("maxNumberOfSubjects", C_PARAM_USER_DEFINED)
    } else {
        designPlan$maxNumberOfSubjects <- n1 + n2
        designPlan$.setParameterType("maxNumberOfSubjects", C_PARAM_GENERATED)
    }

    designPlan$maxNumberOfSubjects1 <- n1
    designPlan$.setParameterType("maxNumberOfSubjects1", C_PARAM_GENERATED)

    designPlan$maxNumberOfSubjects2 <- n2
    designPlan$.setParameterType("maxNumberOfSubjects2", C_PARAM_GENERATED)

    if (design$kMax > 1) {
        designPlan$informationOverStages <- informationOverStages
        designPlan$.setParameterType("informationOverStages", C_PARAM_GENERATED)

        if (planFutility) {
            designPlan$maxInformation <- informationOverStages[kMax, ]
            expected <- vapply(scenarios, "[[", numeric(3L), "expectedInformation")
            designPlan$expectedInformationH0 <- expected[1L, ]
            designPlan$expectedInformationH01 <- expected[2L, ]
            designPlan$expectedInformationH1 <- expected[3L, ]
            for (field in c("maxInformation", "expectedInformationH0", "expectedInformationH01", "expectedInformationH1")) {
                designPlan$.setParameterType(field, C_PARAM_GENERATED)
            }
        } else {
            designPlan$maxInformation <- designCharacteristics$shift / log(lambda1 / lambda2 / thetaH0)^2
            designPlan$.setParameterType("maxInformation", C_PARAM_GENERATED)

            designPlan$expectedInformationH0 <- designCharacteristics$averageSampleNumber0 *
                designCharacteristics$nFixed /
                log(lambda1 / lambda2 / thetaH0)^2
            designPlan$.setParameterType(
                "expectedInformationH0",
                ifelse(!all(is.na(designPlan$expectedInformationH0)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
            )

            designPlan$expectedInformationH01 <- designCharacteristics$averageSampleNumber01 *
                designCharacteristics$nFixed /
                log(lambda1 / lambda2 / thetaH0)^2
            designPlan$.setParameterType(
                "expectedInformationH01",
                ifelse(!all(is.na(designPlan$expectedInformationH01)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
            )

            designPlan$expectedInformationH1 <- designCharacteristics$averageSampleNumber1 *
                designCharacteristics$nFixed /
                log(lambda1 / lambda2 / thetaH0)^2
            designPlan$.setParameterType(
                "expectedInformationH1",
                ifelse(!all(is.na(designPlan$expectedInformationH1)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
            )
        }

        designPlan$.setParameterType("nFixed1", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed2", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed", C_PARAM_NOT_APPLICABLE)
    } else {
        designPlan$nFixed <- n1 + n2
        designPlan$nFixed1 <- n1
        designPlan$.setParameterType("nFixed1", C_PARAM_GENERATED)
        designPlan$nFixed2 <- n2
        designPlan$.setParameterType("nFixed2", C_PARAM_GENERATED)

        designPlan$maxNumberOfSubjects1 <- n1
        designPlan$.setParameterType("maxNumberOfSubjects1", C_PARAM_NOT_APPLICABLE)
        designPlan$maxNumberOfSubjects2 <- n2
        designPlan$.setParameterType("maxNumberOfSubjects2", C_PARAM_NOT_APPLICABLE)

        designPlan$maxInformation <- designCharacteristics$nFixed / log(lambda1 / lambda2 / thetaH0)^2
        designPlan$.setParameterType("maxInformation", C_PARAM_GENERATED)
        designPlan$.setParameterType("informationOverStages", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH0", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH01", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("expectedInformationH1", C_PARAM_NOT_APPLICABLE)
    }

    if (all(is.na(theta))) {
        designPlan$theta <- lambda1 / lambda2
        designPlan$.setParameterType("theta", C_PARAM_GENERATED)
    }

    .addEffectScaleBoundaryDataToDesignPlan(designPlan)

    return(designPlan)
}

#' @title
#' Get Power Counts
#'
#' @description
#' Returns the power, stopping probabilities, and expected sample size for testing mean rates
#' for negative binomial distributed event numbers in two samples at given sample sizes.
#'
#' @inheritParams param_design_with_default
#' @inheritParams param_thetaH0
#' @inheritParams param_lambda_counts
#' @inheritParams param_lambda1_counts
#' @inheritParams param_lambda2_counts
#' @inheritParams param_theta_counts
#' @inheritParams param_fixedExposureTime_counts
#' @inheritParams param_accrualTime_counts
#' @inheritParams param_accrualIntensity_counts
#' @inheritParams param_followUpTime_counts
#' @inheritParams param_maxNumberOfSubjects
#' @inheritParams param_overdispersion_counts
#' @inheritParams param_directionUpper
#' @inheritParams param_maxNumberOfSubjects
#' @inheritParams param_allocationRatioPlanned
#' @inheritParams param_three_dots
#'
#' @details
#' At given design the function calculates the power, stopping probabilities, and expected sample size
#' for testing the ratio of two mean rates of negative binomial distributed event numbers in two samples
#' at given maximum sample size and effect.
#' On either effect-based futility scale, a single mean rate (\code{lambda}) can be combined
#' with multiple rate ratios (\code{theta}). The treatment and control rates are derived
#' separately for each scenario using its planned allocation ratio.
#' With fixed exposure, the total sample size may be specified directly or derived from
#' \code{accrualTime} and \code{accrualIntensity}. When recruitment ends within an allocation
#' block, the reported group sizes count the recruited subjects. Fixed-exposure power and
#' futility conversion use the derived total and the planned allocation ratio.
#' With fixed or variable exposure, a treatment-effect futility
#' limit is a rate ratio standardized at the boundary rate. An effect-estimate limit is
#' a directed, null-centered log rate ratio standardized with each alternative's planned
#' Fisher information. The resulting interim Z boundaries are stored in
#' \code{futilityBoundsZValueScale}. With variable exposure, each group's final information
#' uses individual observation times through the end of follow-up. Interim information
#' is the corresponding design information fraction of that final information. On either effect
#' scale, follow-up can be specified after the last interval of a piecewise recruitment schedule.
#' With variable exposure and a prespecified whole-number total, an incomplete final allocation
#' block uses the usual within-block order. Recruitment is equally spaced within each group.
#' The power calculation is performed either for a fixed exposure time or a variable exposure time with fixed follow-up
#' where the information over the stages is calculated according to the specified information rate in the design.
#' Additionally, an allocation ratio = \code{n1 / n2} can be specified where \code{n1} and \code{n2} are the number
#' of subjects in the two treatment groups. A null hypothesis value \code{thetaH0} can also be specified.
#'
#' @template return_object_trial_design_plan
#' @template how_to_get_help_for_generics
#'
#' @family power functions
#'
#' @template examples_get_power_counts
#'
#' @export
#'
getPowerCounts <- function(
        design = NULL,
        ...,
        directionUpper = NA,
        maxNumberOfSubjects = NA_real_,
        lambda1 = NA_real_,
        lambda2 = NA_real_,
        lambda = NA_real_,
        theta = NA_real_,
        thetaH0 = 1,
        overdispersion = 0,
        fixedExposureTime = NA_real_,
        accrualTime = NA_real_,
        accrualIntensity = NA_real_,
        followUpTime = NA_real_,
        allocationRatioPlanned = NA_real_) {
    if (is.null(design)) {
        design <- .getDefaultDesign(directionUpper = directionUpper, type = "power", ...)
        .warnInCaseOfUnknownArguments(
            functionName = "getPowerCounts",
            ignore = .getDesignArgumentsToIgnoreAtUnknownArgumentCheck(
                design,
                powerCalculationEnabled = TRUE
            ),
            ...
        )
    } else {
        .assertIsTrialDesignGroupSequentialOrFixed(design)
        .warnInCaseOfUnknownArguments(functionName = "getPowerCounts", ...)
        .warnInCaseOfTwoSidedPowerArgument(...)
        .warnInCaseOfTwoSidedPowerIsDisabled(design)
    }

    kMax <- design$kMax
    informationRates <- design$informationRates
    alpha <- design$alpha
    sided <- design$sided
    planFutility <- isTRUE(design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES)
    if (planFutility) {
        design <- design$clone(deep = TRUE)
        design$futilityBoundsZValue <- rep(NA_real_, kMax - 1L)
        design$.setParameterType("futilityBoundsZValue", C_PARAM_PLAN_DEPENDENT)
    }
    designCharacteristics <- if (planFutility) {
        NULL
    } else {
        getDesignCharacteristics(design)
    }

    designPlan <- .getDesignPlanCountData(
        design,
        designCharacteristics,
        objectType = "power",
        sided,
        lambda1,
        lambda2,
        lambda,
        theta,
        thetaH0,
        overdispersion,
        fixedExposureTime,
        accrualTime,
        accrualIntensity,
        followUpTime,
        maxNumberOfSubjects,
        allocationRatioPlanned,
        directionUpper
    )

    designPlan$directionUpper <- directionUpper
    directionUpper <- .getDirectionUpper(designPlan)
    .setValueAndParameterType(designPlan, "directionUpper", directionUpper, C_DIRECTION_UPPER_DEFAULT)
    totalCases <- attr(designPlan, "totalCases")
    attr(designPlan, "totalCases") <- NULL
    allocationRatioPlanned <- designPlan$allocationRatioPlanned
    lambda1 <- designPlan$lambda1
    lambda2 <- designPlan$lambda2
    accrualTime <- designPlan$accrualTime
    if (length(accrualTime) > 1) {
        accrualTime <- accrualTime[-1]
    }

    futilityPerStage <- matrix(NA_real_, kMax - 1, totalCases)
    rejectPerStage <- matrix(NA_real_, kMax, totalCases)
    earlyStop <- rep(NA_real_, totalCases)
    overallReject <- rep(NA_real_, totalCases)

    if (!anyNA(accrualIntensity) || (is.na(fixedExposureTime) && maxNumberOfSubjects == floor(maxNumberOfSubjects))) {
        recruitment <- .getCountDataRecruitmentTimes(designPlan, allocationRatioPlanned, maxNumberOfSubjects)
        recruit1 <- recruitment$recruit1
        recruit2 <- recruitment$recruit2
        n1 <- length(recruit1)
        n2 <- length(recruit2)
        nTotal <- n1 + n2
    } else {
        n2 <- maxNumberOfSubjects / (1 + allocationRatioPlanned)
        n1 <- allocationRatioPlanned * n2
        nTotal <- n1 + n2
        if (!anyNA(accrualTime)) {
            recruit1 <- seq(0, accrualTime, length.out = n1)
            recruit2 <- seq(0, accrualTime, length.out = n2)
        }
    }

    hasMeanRate <- !is.na(lambda) && !anyNA(theta)
    if (hasMeanRate) {
        rates <- .getCountDataPlanningRates(designPlan, totalCases, allocationRatioPlanned)
        lambda1 <- rates$lambda1
        designPlan$lambda1 <- lambda1
        designPlan$lambda2 <- rates$lambda2
    }
    if (planFutility) {
        designPlan$maxNumberOfSubjects <- nTotal
        .resolvePowerFutility(designPlan, "getPowerCounts")
    }
    calculationDesign <- design
    scenarioBounds <- designPlan$futilityBoundsZValueScale
    useScenarioBounds <- NCOL(scenarioBounds) > 1L
    if (useScenarioBounds) {
        calculationDesign <- design$clone(deep = TRUE)
    }
    for (iCase in seq_len(totalCases)) {
        if (useScenarioBounds) {
            .setPowerFutilityScenario(calculationDesign, scenarioBounds[, iCase])
        }
        if (hasMeanRate) {
            lambda2 <- rates$lambda2[iCase]
        }
        if (!is.na(fixedExposureTime)) {
            varianceEstimate <- .getVarianceEstimate(lambda1[iCase], lambda2, allocationRatioPlanned,
                overdispersion, accrualTime, followUpTime, fixedExposureTime, NA_real_, NA_real_)
        } else {
            information <- .getFisherInformationCountDataAtAnalysisTime(
                lambda1[iCase], lambda2, overdispersion, fixedExposureTime,
                max(accrualTime) + followUpTime, recruit1, recruit2
            )
            varianceEstimate <- nTotal / information
        }
        oneSidedFactor <- ifelse(sided == 1, 2 * directionUpper - 1, 1)
        powerAndAverageSampleNumber <- getPowerAndAverageSampleNumber(
            design = calculationDesign,
            theta = oneSidedFactor * log(lambda1[iCase] / lambda2 / thetaH0) / sqrt(varianceEstimate),
            nMax = nTotal
        )

        futilityPerStage[, iCase] <- powerAndAverageSampleNumber$futilityPerStage
        rejectPerStage[, iCase] <- powerAndAverageSampleNumber$rejectPerStage
        overallReject[iCase] <- powerAndAverageSampleNumber$overallReject
        earlyStop[iCase] <- sum(powerAndAverageSampleNumber$earlyStop[1:(design$kMax - 1), ], na.rm = TRUE)
    }

    designPlan$lambda1 <- lambda1
    if (!hasMeanRate) {
        designPlan$lambda2 <- lambda2
    }

    designPlan$maxNumberOfSubjects <- n1 + n2
    designPlan$.setParameterType(
        "maxNumberOfSubjects",
        ifelse(anyNA(accrualIntensity), C_PARAM_USER_DEFINED, C_PARAM_GENERATED)
    )

    designPlan$maxNumberOfSubjects1 <- n1
    designPlan$.setParameterType(
        "maxNumberOfSubjects1",
        ifelse(allocationRatioPlanned == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
    )

    designPlan$maxNumberOfSubjects2 <- n2
    designPlan$.setParameterType(
        "maxNumberOfSubjects2",
        ifelse(allocationRatioPlanned == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
    )

    if (design$kMax > 1) {
        designPlan$futilityPerStage <- futilityPerStage
        designPlan$.setParameterType(
            "futilityPerStage",
            ifelse(
                !all(is.na(futilityPerStage)) && any(futilityPerStage > 1e-06, na.rm = TRUE),
                C_PARAM_GENERATED,
                C_PARAM_NOT_APPLICABLE
            )
        )

        designPlan$futilityStop <- base::colSums(futilityPerStage, na.rm = TRUE)
        designPlan$.setParameterType(
            "futilityStop",
            ifelse(
                !all(is.na(designPlan$futilityStop)) &&
                    any(designPlan$futilityStop > 1e-06, na.rm = TRUE),
                C_PARAM_GENERATED,
                C_PARAM_NOT_APPLICABLE
            )
        )

        designPlan$rejectPerStage <- rejectPerStage
        designPlan$.setParameterType("rejectPerStage", C_PARAM_GENERATED)

        designPlan$earlyStop <- earlyStop
        designPlan$.setParameterType(
            "earlyStop",
            ifelse(!all(is.na(earlyStop)), C_PARAM_GENERATED, C_PARAM_NOT_APPLICABLE)
        )

        designPlan$.setParameterType("nFixed1", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed2", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("nFixed", C_PARAM_NOT_APPLICABLE)
    } else {
        designPlan$nFixed <- n1 + n2
        designPlan$.setParameterType(
            "nFixed",
            ifelse(anyNA(accrualIntensity), C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
        )

        designPlan$nFixed1 <- n1
        designPlan$.setParameterType(
            "nFixed1",
            ifelse(allocationRatioPlanned == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
        )
        designPlan$nFixed2 <- n2
        designPlan$.setParameterType(
            "nFixed2",
            ifelse(allocationRatioPlanned == 1, C_PARAM_NOT_APPLICABLE, C_PARAM_GENERATED)
        )
        designPlan$.setParameterType("maxNumberOfSubjects1", C_PARAM_NOT_APPLICABLE)
        designPlan$.setParameterType("maxNumberOfSubjects2", C_PARAM_NOT_APPLICABLE)
        if (is.na(designPlan$maxNumberOfSubjects)) {
            designPlan$maxNumberOfSubjects <- designPlan$nFixed
        }
    }

    designPlan$overallReject <- overallReject
    designPlan$.setParameterType("overallReject", C_PARAM_GENERATED)

    if (all(is.na(theta))) {
        designPlan$theta <- lambda1 / lambda2
        designPlan$.setParameterType("theta", C_PARAM_GENERATED)
    }

    .addEffectScaleBoundaryDataToDesignPlan(designPlan)

    return(designPlan)
}
