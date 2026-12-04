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

.usesExactRatesStageSizes <- function(plan) {
    return(.isTrialDesignPlanRates(plan) && isFALSE(plan$normalApproximation) &&
        (plan$.isPowerObject() || (plan$.isSampleSizeObject() &&
            isTRUE(plan$.design$futilityBoundsScale %in% C_PLAN_DEPENDENT_FUTILITY_SCALES))))
}

.assertExactRatesDesign <- function(plan, functionName) {
    design <- plan$.design
    if (!.isTrialDesignGroupSequential(design) || design$kMax < 2L || design$sided != 1L ||
            any(design$delayedInformation > 0, na.rm = TRUE)) {
        stopConflictingArguments("Exact binomial power requires a one-sided group sequential design without delayed information.",
            functionName = functionName, parameter = "normalApproximation", value = FALSE,
            relatedParameter = "design", relatedValue = .getClassName(design),
            constraint = "one-sided group sequential design with at least two fixed analyses and no delayed information",
            context = list(sided = design$sided, kMax = design$kMax, delayedInformation = design$delayedInformation),
            diagnosticId = "rates.exact_power_design")
    }
}

.getRoundedRatesStageSizes <- function(design, n) {
    return(round(design$informationRates * n))
}

.getExactRatesCumulativeSubjects <- function(plan) {
    design <- plan$.design
    .assertExactRatesDesign(plan, "getPowerRates")
    n <- plan$maxNumberOfSubjects
    .assertIsInClosedInterval(n, "maxNumberOfSubjects", lower = 1, upper = .Machine$integer.max)
    .assertIsSingleInteger(n, "maxNumberOfSubjects", validateType = FALSE)
    sizes <- .getRoundedRatesStageSizes(design, n)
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

.getExactRatesPower <- function(plan, rates = plan$pi1) {
    sizes <- as.numeric(plan$numberOfSubjects)
    limits <- .getExactRatesDecisionLimits(plan, sizes)
    increments <- diff(c(0, sizes))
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

.getExactRatesSampleSize <- function(plan) {
    limit <- getOption("rpact.exactRatesSearchLimit", 1000L)
    .assertIsSingleInteger(limit, "rpact.exactRatesSearchLimit", validateType = FALSE)
    .assertIsInClosedInterval(limit, "rpact.exactRatesSearchLimit", lower = 1, upper = .Machine$integer.max)
    design <- plan$.design
    k <- design$kMax
    target <- 1 - plan$getBeta()
    alternatives <- plan$pi1
    pending <- seq_along(alternatives)
    sizes <- reject <- matrix(NA_real_, k, length(pending))
    bounds <- futility <- matrix(NA_real_, k - 1L, length(pending))
    expected <- matrix(NA_real_, 3L, length(pending))

    # One-sample information uses the null rate, so each N has one set of
    # cutoffs shared by all alternatives. Retain the winning column per rate.
    candidate <- plan$clone(deep = TRUE)
    candidate$pi1 <- alternatives[1L]
    candidate$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    upper <- pmin(.getCriticalValues(design, seq_len(k - 1L)) - 0.01, C_FUTILITY_BOUNDS_MAX_VALUE)
    n <- as.numeric(k)
    while (length(pending) > 0L && n <= limit) {
        cumulative <- .getRoundedRatesStageSizes(design, n)
        if (all(diff(c(0, cumulative)) >= 1)) {
            candidate$maxNumberOfSubjects <- n
            candidate$numberOfSubjects <- matrix(cumulative, ncol = 1L)
            directed <- .getDirectedPlanFutilityBounds(candidate)
            # A positive one-sample bound grows with sqrt(rounded stage size).
            # Once above the allowed Z limit it stays above it for all larger N.
            if (any(directed > upper)) {
                break
            }
            candidate$futilityBoundsZValueScale <- directed
            power <- .getExactRatesPower(candidate, alternatives[pending])
            hit <- which(power$overallReject >= target)
            if (length(hit) > 0L) {
                columns <- pending[hit]
                sizes[, columns] <- cumulative
                bounds[, columns] <- as.numeric(directed)
                reject[, columns] <- power$rejectPerStage[, hit, drop = FALSE]
                futility[, columns] <- power$futilityPerStage[, hit, drop = FALSE]
                midpoint <- (plan$thetaH0 + alternatives[columns]) / 2
                reference <- .getExactRatesPower(candidate, c(plan$thetaH0, midpoint))
                expected[, columns] <- rbind(rep(reference$averageSampleNumber[1L], length(hit)),
                    reference$averageSampleNumber[-1L], power$averageSampleNumber[hit])
                pending <- pending[-hit]
            }
        }
        n <- n + 1
    }
    if (length(pending) > 0L) {
        stopConflictingArguments("No admissible sample size up to ", limit, " attains target power ",
            target, " for pi1 = ", .arrayToString(alternatives[pending]), ".",
            functionName = "getSampleSizeRates", parameter = "pi1", value = alternatives[pending],
            relatedParameter = "rpact.exactRatesSearchLimit", relatedValue = limit,
            constraint = "target power attained at an admissible integer sample size within the search limit",
            context = list(targetPower = target, lastCandidate = min(n, limit)),
            diagnosticId = "rates.exact_sample_size_target_not_found")
    }
    plan$futilityBoundsZValueScale <- bounds
    plan$futilityBoundsPValueScale <- stats::pnorm(-bounds)
    plan$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    plan$.setParameterType("futilityBoundsPValueScale", C_PARAM_GENERATED)
    return(list(informationRates = matrix(design$informationRates, ncol = 1L),
        maxNumberOfSubjects = sizes[k, ], numberOfSubjects = sizes, rejectPerStage = reject,
        futilityPerStage = futility, expectedNumberOfSubjectsH0 = expected[1L, ],
        expectedNumberOfSubjectsH01 = expected[2L, ], expectedNumberOfSubjectsH1 = expected[3L, ]))
}
