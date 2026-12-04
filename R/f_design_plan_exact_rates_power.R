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

#' @include f_design_plan_rates.R
NULL

.isExactRatesPowerPlan <- function(plan) {
    return(.isTrialDesignPlanRates(plan) && plan$.isPowerObject() && isFALSE(plan$normalApproximation))
}

.getExactRatesCumulativeSubjects <- function(plan) {
    design <- plan$.design
    if (!.isTrialDesignGroupSequential(design) || design$kMax < 2L || design$sided != 1L ||
            any(design$delayedInformation > 0, na.rm = TRUE)) {
        stopConflictingArguments("Exact binomial power requires a one-sided group sequential design without delayed information.",
            functionName = "getPowerRates", parameter = "normalApproximation", value = FALSE,
            relatedParameter = "design", relatedValue = .getClassName(design),
            constraint = "one-sided group sequential design with at least two fixed analyses and no delayed information",
            context = list(sided = design$sided, kMax = design$kMax, delayedInformation = design$delayedInformation),
            diagnosticId = "rates.exact_power_design")
    }
    n <- plan$maxNumberOfSubjects
    .assertIsInClosedInterval(n, "maxNumberOfSubjects", lower = 1, upper = .Machine$integer.max)
    .assertIsSingleInteger(n, "maxNumberOfSubjects", validateType = FALSE)
    sizes <- round(design$informationRates * n)
    if (any(diff(c(0, sizes)) < 1)) {
        stopConflictingArguments("Every exact binomial analysis must add at least one subject.",
            functionName = "getPowerRates", parameter = "maxNumberOfSubjects", value = n,
            relatedParameter = "informationRates", relatedValue = design$informationRates,
            constraint = "strictly increasing positive rounded cumulative sizes",
            context = list(cumulativeSubjects = sizes), diagnosticId = "rates.exact_power_stage_sizes")
    }
    return(sizes)
}

# Count favorable outcomes (failures for a lower-tail alternative), so the
# rejection and futility sets are contiguous in the same direction at every look.
.getExactRatesDecisionLimits <- function(plan, sizes) {
    design <- plan$.design
    interim <- seq_len(design$kMax - 1L)
    futility <- as.numeric(.getPlanFutilityZValues(plan, interim))
    enabled <- is.na(design$futilityStops) | design$futilityStops
    futility[!enabled | futility <= C_FUTILITY_BOUNDS_MIN_VALUE] <- NA_real_
    critical <- .getCriticalValues(design)
    reject <- sizes + 1
    futilityCutoff <- rep(-1, length(interim))
    for (stage in seq_along(sizes)) {
        n <- sizes[stage]
        counts <- 0:n
        p <- if (.getDirectionUpper(plan)) {
            stats::pbinom(counts - 1, n, plan$thetaH0, lower.tail = FALSE)
        } else {
            stats::pbinom(n - counts, n, plan$thetaH0)
        }
        z <- .getOneMinusQNorm(p)
        reject[stage] <- sum(z < critical[stage])
        if (stage < design$kMax && !is.na(futility[stage])) {
            futilityCutoff[stage] <- min(reject[stage], sum(z <= futility[stage])) - 1
        }
    }
    return(list(reject = reject, futility = futilityCutoff))
}

.getExactRatesPower <- function(plan) {
    sizes <- as.numeric(plan$numberOfSubjects)
    limits <- .getExactRatesDecisionLimits(plan, sizes)
    increments <- diff(c(0, sizes))
    rates <- plan$pi1
    if (!.getDirectionUpper(plan)) {
        rates <- 1 - rates
    }
    kMax <- length(sizes)
    reject <- matrix(0, kMax, length(rates))
    futility <- matrix(0, kMax - 1L, length(rates))
    expected <- numeric(length(rates))
    for (i in seq_along(rates)) {
        mass <- 1
        for (stage in seq_len(kMax)) {
            n <- increments[stage]
            expected[i] <- expected[i] + n * sum(mass)
            previous <- which(mass > 0) - 1
            if (stage == kMax) {
                tail <- stats::pbinom(limits$reject[stage] - previous - 1, n, rates[i], lower.tail = FALSE)
                reject[stage, i] <- sum(mass[previous + 1] * tail)
            } else {
                added <- 0:n
                probability <- stats::dbinom(added, n, rates[i])
                nextMass <- numeric(sizes[stage] + 1)
                for (count in previous) {
                    index <- count + added + 1
                    nextMass[index] <- nextMass[index] + mass[count + 1] * probability
                }
                counts <- 0:sizes[stage]
                success <- counts >= limits$reject[stage]
                stopped <- counts <= limits$futility[stage]
                reject[stage, i] <- sum(nextMass[success])
                futility[stage, i] <- sum(nextMass[stopped])
                nextMass[success | stopped] <- 0
                mass <- nextMass
            }
        }
    }
    return(list(averageSampleNumber = expected, overallReject = colSums(reject),
        overallFutility = colSums(futility), overallEarlyStop = colSums(reject[-kMax, , drop = FALSE]) + colSums(futility),
        rejectPerStage = reject, futilityPerStage = futility))
}
