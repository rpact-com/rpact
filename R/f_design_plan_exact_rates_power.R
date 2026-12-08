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
    inverse <- .isTrialDesignInverseNormal(design) &&
        design$kMax %in% c(2L, 3L)
    sequential <- .isTrialDesignGroupSequential(design) && design$kMax >= 2L
    if (!(sequential || inverse) || design$sided != 1L ||
            any(design$delayedInformation > 0, na.rm = TRUE)) {
        stopConflictingArguments("Use a one-sided group sequential design or an inverse normal design with two or three analyses, without delayed information.",
            functionName = functionName, parameter = "normalApproximation", value = FALSE,
            relatedParameter = "design", relatedValue = .getClassName(design),
            constraint = "one-sided group sequential with at least two analyses or two- or three-stage inverse normal; no delayed information",
            context = list(sided = design$sided, kMax = design$kMax, delayedInformation = design$delayedInformation,
                conservative = plan$conservative),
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
.getExactRatesBinomialScores <- function(plan, n) {
    counts <- 0:n
    p <- if (.getDirectionUpper(plan)) {
        stats::pbinom(counts - 1, n, plan$thetaH0, lower.tail = FALSE)
    } else {
        stats::pbinom(n - counts, n, plan$thetaH0)
    }
    # Preserve the exact Z = 0 tie at the central favorable count.
    if (plan$thetaH0 == 0.5 && n %% 2 == 1) {
        p[(n + 1) / 2 + 1] <- 0.5
    }
    return(.getOneMinusQNorm(p))
}

.getExactRatesFutilityLimits <- function(plan) {
    design <- plan$.design
    interim <- seq_len(design$kMax - 1L)
    futility <- as.numeric(.getPlanFutilityZValues(plan, interim))
    return(.getActiveFutilityZBounds(futility, design$futilityStops))
}

.getExactRatesDecisionLimits <- function(plan, sizes) {
    design <- plan$.design
    interim <- seq_len(design$kMax - 1L)
    futility <- .getExactRatesFutilityLimits(plan)
    critical <- .getCriticalValues(design)
    reject <- sizes + 1
    futilityCutoff <- rep(-1, length(interim))
    for (stage in seq_along(sizes)) {
        z <- .getExactRatesBinomialScores(plan, sizes[stage])
        reject[stage] <- sum(z < critical[stage])
        if (stage < design$kMax && !is.na(futility[stage])) {
            futilityCutoff[stage] <- min(reject[stage], sum(z <= futility[stage])) - 1
        }
    }
    return(list(reject = reject, futility = futilityCutoff))
}

.getExactInverseRatesFinalCutoffs <- function(previousTerms, finalTerms, denominator, critical, firstTerm = 0) {
    # The first rejecting count, or one past the largest count if none
    # rejects. Compare the statistic directly, including equality, using
    # the same summation order as the inverse normal simulation.
    low <- rep(-1, length(previousTerms))
    high <- rep(as.double(length(finalTerms)), length(previousTerms))
    while (any(high - low > 1)) {
        active <- which(high - low > 1)
        mid <- floor((low[active] + high[active]) / 2)
        statistic <- (firstTerm + (previousTerms[active] + finalTerms[mid + 1])) / denominator
        rejects <- statistic >= critical
        high[active[rejects]] <- mid[rejects]
        low[active[!rejects]] <- mid[!rejects]
    }
    return(high)
}

.getExactInverseNormalRatesPower <- function(plan, sizes, rates) {
    design <- plan$.design
    k <- length(sizes)
    information <- design$informationRates
    critical <- .getCriticalValues(design)
    lower <- .getExactRatesFutilityLimits(plan)
    cohorts <- diff(c(0, sizes))
    weights <- sqrt(diff(c(0, information)))
    first <- .getExactRatesBinomialScores(plan, cohorts[1L])
    success <- first >= critical[1L]
    stopped <- !success & !is.na(lower[1L]) & first <= lower[1L]
    continuing <- !(success | stopped)
    firstTerms <- weights[1L] * first[continuing]
    mass <- vapply(rates, stats::dbinom, numeric(cohorts[1L] + 1), x = 0:cohorts[1L], size = cohorts[1L])
    reject <- matrix(0, k, length(rates))
    futility <- matrix(0, k - 1L, length(rates))
    reject[1L, ] <- colSums(mass[success, , drop = FALSE])
    futility[1L, ] <- colSums(mass[stopped, , drop = FALSE])
    firstMass <- mass[continuing, , drop = FALSE]

    finalTerms <- weights[k] * .getExactRatesBinomialScores(plan, cohorts[k])
    if (k == 2L) {
        cutoff <- .getExactInverseRatesFinalCutoffs(firstTerms, finalTerms, sqrt(information[k]), critical[k])
        for (i in seq_along(rates)) {
            tail <- stats::pbinom(cutoff - 1, cohorts[k], rates[i], lower.tail = FALSE)
            reject[k, i] <- sum(firstMass[, i] * tail)
        }
    } else {
        secondTerms <- weights[2L] * .getExactRatesBinomialScores(plan, cohorts[2L])
        secondMass <- vapply(rates, stats::dbinom, numeric(cohorts[2L] + 1), x = 0:cohorts[2L], size = cohorts[2L])
        finalTails <- vapply(rates, stats::pbinom, numeric(cohorts[k] + 2), q = -1:cohorts[k],
            size = cohorts[k], lower.tail = FALSE)
        # Process one continuing first-stage count at a time. Paths with
        # equal total counts can have different weighted scores at stage two.
        for (j in seq_along(firstTerms)) {
            score <- (firstTerms[j] + secondTerms) / sqrt(information[2L])
            success <- score >= critical[2L]
            stopped <- !success & !is.na(lower[2L]) & score <= lower[2L]
            continuing <- !(success | stopped)
            cutoff <- .getExactInverseRatesFinalCutoffs(secondTerms[continuing], finalTerms,
                sqrt(information[k]), critical[k], firstTerm = firstTerms[j])
            reject[2L, ] <- reject[2L, ] + firstMass[j, ] * colSums(secondMass[success, , drop = FALSE])
            futility[2L, ] <- futility[2L, ] + firstMass[j, ] * colSums(secondMass[stopped, , drop = FALSE])
            reject[k, ] <- reject[k, ] + firstMass[j, ] * colSums(secondMass[continuing, , drop = FALSE] *
                finalTails[cutoff + 1, , drop = FALSE])
        }
    }
    early <- numeric(length(rates))
    expected <- rep(sizes[1L], length(rates))
    for (stage in seq_len(k - 1L)) {
        early <- early + reject[stage, ] + futility[stage, ]
        expected <- expected + cohorts[stage + 1L] * (1 - early)
    }
    return(list(averageSampleNumber = expected, overallReject = colSums(reject),
        overallFutility = colSums(futility), overallEarlyStop = early,
        rejectPerStage = reject, futilityPerStage = futility))
}

.getExactRatesPower <- function(plan, rates = plan$pi1) {
    sizes <- as.numeric(plan$numberOfSubjects)
    increments <- diff(c(0, sizes))
    if (!.getDirectionUpper(plan)) {
        rates <- 1 - rates
    }
    if (.isTrialDesignInverseNormal(plan$.design)) {
        return(.getExactInverseNormalRatesPower(plan, sizes, rates))
    }
    limits <- .getExactRatesDecisionLimits(plan, sizes)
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

.setExactRatesCandidate <- function(plan, n, sizes) {
    plan$maxNumberOfSubjects <- n
    plan$numberOfSubjects <- matrix(sizes, ncol = 1L)
    plan$futilityBoundsZValueScale <- .getDirectedPlanFutilityBounds(plan)
}

# Every admissible rounded schedule at or above n has at least these cohort
# sizes. Subtract the rounding errors at both ends of the middle cohort.
.getThreeStageRatesLowerSchedule <- function(design, n) {
    fractions <- diff(c(0, design$informationRates))
    roundingError <- c(0.5, 1, 0.5)
    margin <- 8 * .Machine$double.eps * n
    cohorts <- pmax(1, ceiling(n * fractions - roundingError - margin))
    return(cumsum(cohorts))
}

.getExactRatesDesignMaximum <- function(candidate, upper, limit) {
    design <- candidate$.design
    threeStageInverse <- .isTrialDesignInverseNormal(design) && design$kMax == 3L
    # Positive directed bounds increase with each cohort size. For three
    # stages, binary search on their lower schedule certifies an outer limit.
    positive <- as.numeric(candidate$futilityBoundsZValueScale) > 0
    lower <- 0
    higher <- as.numeric(.Machine$integer.max) + 1
    while (higher - lower > 1) {
        n <- floor((lower + higher) / 2)
        sizes <- if (threeStageInverse) {
            .getThreeStageRatesLowerSchedule(design, n)
        } else {
            pmax(1, .getRoundedRatesStageSizes(design, n))
        }
        .setExactRatesCandidate(candidate, n, sizes)
        if (any(candidate$futilityBoundsZValueScale[positive] > upper[positive])) {
            higher <- n
        } else {
            lower <- n
        }
    }
    # A missing first stage also rules out all smaller totals. Limit work on
    # rounded schedule gaps beyond the user's search budget.
    boundaryLimit <- lower
    while (lower >= design$kMax) {
        sizes <- .getRoundedRatesStageSizes(design, lower)
        if (sizes[1L] == 0) {
            return(0)
        }
        if (all(diff(sizes) >= 1)) {
            if (threeStageInverse) {
                .setExactRatesCandidate(candidate, lower, sizes)
            }
            if (!threeStageInverse || all(candidate$futilityBoundsZValueScale <= upper)) {
                break
            }
        }
        if (lower > limit && boundaryLimit - lower >= limit) {
            stopConflictingArguments("The finite design endpoint cannot be certified within the search limit ", limit, ".",
                functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
                relatedParameter = "informationRates", relatedValue = design$informationRates,
                constraint = "sufficient search budget to resolve rounded stage sizes at the design endpoint",
                context = list(boundaryLimit = boundaryLimit, lastCandidate = lower),
                diagnosticId = "rates.exact_conservative_schedule_limit")
        }
        lower <- lower - 1
    }
    if (lower > limit) {
        stopConflictingArguments("The largest admissible sample size is ", lower,
            "; the conservative result cannot be certified within the search limit ", limit, ".",
            functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
            relatedParameter = "futilityBounds", relatedValue = design$futilityBounds,
            constraint = "search limit includes the largest admissible sample size",
            context = list(designMaximum = lower), diagnosticId = "rates.exact_conservative_search_limit")
    }
    return(lower)
}

.getExactRatesTailSizes <- function(design, n, stages, inverse) {
    if (inverse && design$kMax == 3L) {
        # The middle cohort can shrink at a larger total. Certify all future
        # admissible totals using their common cohort-size lower bounds.
        return(diff(c(0, .getThreeStageRatesLowerSchedule(design, n))))
    }
    sizes <- .getRoundedRatesStageSizes(design, n)
    if (inverse) {
        return(diff(c(0, sizes)))
    }
    return(sizes[stages])
}

.getExactRatesTailStart <- function(plan, alternative, limit) {
    design <- plan$.design
    k <- design$kMax
    enabled <- rep_len(is.na(design$futilityStops) | design$futilityStops, k - 1L)
    stages <- c(which(enabled), k)
    critical <- .getCriticalValues(design, k)
    delta <- alternative - plan$thetaH0
    if (!.getDirectionUpper(plan)) {
        delta <- -delta
    }

    # Count favorable outcomes. At stage size m, an observed proportion above
    # q0 + sqrt(-log(a)/(2*m)) has exact null p-value < a (Hoeffding).
    # Under q1 = q0 + delta, missing this proportion
    # costs at most beta / length(stages) once the stage size exceeds required.
    # A union bound then gives failure probability at most beta.
    inverse <- .isTrialDesignInverseNormal(design)
    if (inverse) {
        # If every independent cohort Z score exceeds h, all interim
        # combinations clear nonpositive limits and the final sum clears its
        # critical value. Round h upwards to protect the weighted comparison.
        stages <- seq_len(k)
        weights <- sqrt(diff(c(0, design$informationRates)) / design$informationRates[k])
        critical <- max(0, critical) / sum(weights) + 32 * .Machine$double.eps * max(1, critical)
        logLevels <- rep(stats::pnorm(-critical, log.p = TRUE), k)
    } else {
        # Cumulative looks clear nonpositive interim limits at p < 1/2.
        logLevels <- c(rep(log(0.5), length(stages) - 1L), stats::pnorm(-critical, log.p = TRUE))
    }
    logFailure <- log(plan$getBeta()) - log(length(stages))
    required <- (sqrt(-logLevels) + sqrt(-logFailure))^2 / (2 * delta^2)
    required <- required * (1 + 32 * .Machine$double.eps)
    sizes <- .getExactRatesTailSizes(design, limit, stages, inverse)
    if (delta <= 0 || critical > C_QNORM_MAXIMUM || any(sizes <= required)) {
        stopConflictingArguments("Power for pi1 = ", alternative,
            " cannot be certified for all larger admissible sizes within the search limit ", limit, ".",
            functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
            relatedParameter = "pi1", relatedValue = alternative,
            constraint = "search limit includes a sample size certifying the power tail",
            context = list(stages = stages, requiredStageSizesExclusive = required, targetPower = 1 - plan$getBeta()),
            diagnosticId = "rates.exact_conservative_tail_limit")
    }
    lower <- 0
    higher <- as.numeric(limit)
    while (higher - lower > 1) {
        n <- floor((lower + higher) / 2)
        # The actual cumulative sizes, two-stage cohort sizes and three-stage
        # cohort lower bounds used here are all nondecreasing in n.
        sizes <- .getExactRatesTailSizes(design, n, stages, inverse)
        if (all(sizes > required)) {
            higher <- n
        } else {
            lower <- n
        }
    }
    # The certificate also covers schedules with coincident looks, but the
    # starting plan itself must be attainable within the user's search budget.
    while (higher <= limit && any(diff(c(0, .getRoundedRatesStageSizes(design, higher))) < 1)) {
        higher <- higher + 1
    }
    if (higher > limit) {
        stopConflictingArguments("No admissible certified starting size for pi1 = ", alternative,
            " was found within the search limit ", limit, ".",
            functionName = "getSampleSizeRates", parameter = "rpact.exactRatesSearchLimit", value = limit,
            relatedParameter = "informationRates", relatedValue = design$informationRates,
            constraint = "strictly increasing rounded sizes at a certified starting total within the search limit",
            context = list(alternative = alternative), diagnosticId = "rates.exact_conservative_tail_schedule")
    }
    return(higher)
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
    minimum <- rep(NA_real_, length(pending))

    # One-sample information uses the null rate, shared by all alternatives.
    candidate <- plan$clone(deep = TRUE)
    candidate$pi1 <- alternatives[1L]
    candidate$.setParameterType("futilityBoundsZValueScale", C_PARAM_GENERATED)
    upper <- pmin(.getCriticalValues(design, seq_len(k - 1L)) - 0.01, C_FUTILITY_BOUNDS_MAX_VALUE)
    n <- as.numeric(k)
    step <- 1
    starts <- rep(limit, length(alternatives))
    if (plan$conservative) {
        .setExactRatesCandidate(candidate, k, seq_len(k))
        if (any(candidate$futilityBoundsZValueScale > 0)) {
            designMaximum <- .getExactRatesDesignMaximum(candidate, upper, limit)
            starts[] <- designMaximum
        } else {
            designMaximum <- Inf
            starts <- vapply(alternatives, .getExactRatesTailStart, numeric(1L), plan = plan, limit = limit)
        }
        n <- max(starts)
        step <- -1
    }
    while (length(pending) > 0L && n >= k && n <= limit) {
        if (plan$conservative) {
            n <- min(n, max(starts[pending]))
        }
        cumulative <- .getRoundedRatesStageSizes(design, n)
        if (all(diff(c(0, cumulative)) >= 1)) {
            .setExactRatesCandidate(candidate, n, cumulative)
            if (any(candidate$futilityBoundsZValueScale > upper)) {
                # With two interims a rounded cohort can shrink at the next
                # total, bringing the second weighted limit back into range.
                if (k == 3L && .isTrialDesignInverseNormal(design)) {
                    n <- n + step
                    next
                }
                break
            }
            evaluating <- pending[n <= starts[pending]]
            power <- .getExactRatesPower(candidate, alternatives[evaluating])
            attained <- power$overallReject >= target
            minimum[evaluating[attained]] <- n
            if (plan$conservative) {
                # Descending: the first miss closes the terminal run of hits.
                pending <- setdiff(pending, evaluating[!attained])
            } else {
                pending <- pending[!attained]
            }
        }
        n <- n + step
    }
    if (plan$conservative && is.finite(designMaximum) && anyNA(minimum)) {
        stopConflictingArguments("No conservative sample size exists for pi1 = ",
            .arrayToString(alternatives[is.na(minimum)]), " within the finite admissible design range.",
            functionName = "getSampleSizeRates", parameter = "pi1", value = alternatives[is.na(minimum)],
            relatedParameter = "futilityBounds", relatedValue = design$futilityBounds,
            constraint = "a nonempty admissible range ending at a size attaining target power",
            context = list(targetPower = target, boundaryLimit = designMaximum),
            diagnosticId = "rates.exact_conservative_target_unattainable")
    }
    if (anyNA(minimum)) {
        stopConflictingArguments("No admissible sample size up to ", limit, " attains target power ",
            target, " for pi1 = ", .arrayToString(alternatives[pending]), ".",
            functionName = "getSampleSizeRates", parameter = "pi1", value = alternatives[pending],
            relatedParameter = "rpact.exactRatesSearchLimit", relatedValue = limit,
            constraint = "target power attained at an admissible integer sample size within the search limit",
            context = list(targetPower = target, lastCandidate = min(n, limit)),
            diagnosticId = "rates.exact_sample_size_target_not_found")
    }
    sizes <- reject <- matrix(NA_real_, k, length(minimum))
    bounds <- futility <- matrix(NA_real_, k - 1L, length(minimum))
    expected <- matrix(NA_real_, 3L, length(minimum))
    for (i in seq_along(minimum)) {
        sizes[, i] <- .getRoundedRatesStageSizes(design, minimum[i])
        .setExactRatesCandidate(candidate, minimum[i], sizes[, i])
        bounds[, i] <- as.numeric(candidate$futilityBoundsZValueScale)
        midpoint <- (plan$thetaH0 + alternatives[i]) / 2
        power <- .getExactRatesPower(candidate, c(plan$thetaH0, midpoint, alternatives[i]))
        expected[, i] <- power$averageSampleNumber
        reject[, i] <- power$rejectPerStage[, 3L]
        futility[, i] <- power$futilityPerStage[, 3L]
    }
    if (plan$conservative) {
        plan$targetPowerIntervals <- data.frame(scenario = seq_along(minimum), alternative = alternatives,
            lower = minimum, upper = designMaximum, upperAtDesignLimit = is.finite(designMaximum))
        plan$.setParameterType("targetPowerIntervals", C_PARAM_GENERATED)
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
